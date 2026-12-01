# Run manually from the package root after the acreage build. Never overwrite a tag.
keep_n <- 6L
repo <- "dylan-turner25/rfsa"
asset <- "data-raw/fsaCropAcreage/output/fsaCropAcreage.rds"

# Enter the date of the newest FSA source file and its name/URL explicitly.
fsa_file_date <- readline("FSA source file date (YYYY-MM-DD): ")
fsa_source <- readline("FSA source file name and URL: ")
if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", fsa_file_date) ||
    is.na(as.Date(fsa_file_date, format = "%Y-%m-%d")) || !nzchar(fsa_source)) {
  stop("Supply a valid FSA file date and source.")
}
tag <- paste0("acreage-", fsa_file_date)
local <- readRDS(asset)
releases <- gh::gh("GET /repos/{owner}/{repo}/releases", owner = "dylan-turner25",
                   repo = "rfsa", .limit = Inf)
tags <- vapply(releases, function(x) x$tag_name, character(1))
# Also reject an existing git tag without a release. Only a 404 means absent.
existing_tag <- tryCatch(
  gh::gh("GET /repos/{owner}/{repo}/git/ref/tags/{tag}", owner = "dylan-turner25",
         repo = "rfsa", tag = tag),
  error = function(e) { if (inherits(e, "http_error_404")) NULL else stop(e) }
)
if (tag %in% tags || !is.null(existing_tag)) stop("Tag already exists: ", tag)
piggyback::pb_release_create(repo = repo, tag = tag, name = tag,
                             body = paste("FSA source:", fsa_source, "\nFSA file date:", fsa_file_date))
# piggyback caches the release list; clear it so the new release is visible to pb_upload().
piggyback::.pb_cache_clear()
piggyback::pb_upload(asset, repo = repo, tag = tag, overwrite = FALSE)

verification_dir <- tempfile("verify-acreage-")
dir.create(verification_dir)
tryCatch({
  piggyback::pb_download("fsaCropAcreage.rds", repo = repo, tag = tag, dest = verification_dir)
  remote <- readRDS(file.path(verification_dir, "fsaCropAcreage.rds"))
  if (!identical(dim(local), dim(remote)) || !identical(names(local), names(remote))) {
    stop("Release verification failed; retention was not run.")
  }
}, finally = unlink(verification_dir, recursive = TRUE))
message("Verified ", tag, ": rows and columns match.")

# Delete only old acreage releases, and only after explicit confirmation.
releases <- gh::gh("GET /repos/{owner}/{repo}/releases", owner = "dylan-turner25",
                   repo = "rfsa", .limit = Inf)
tags <- vapply(releases, function(x) x$tag_name, character(1))
acreage_tags <- sort(unique(c(tags[grepl("^acreage-[0-9]{4}-[0-9]{2}-[0-9]{2}$", tags)], tag)),
                     decreasing = TRUE)
to_delete <- setdiff(acreage_tags, head(acreage_tags, keep_n))
if (length(to_delete)) {
  cat("Releases proposed for deletion:\n", paste(to_delete, collapse = "\n"), "\n")
  if (identical(readline("Type DELETE to confirm: "), "DELETE")) {
    for (old_tag in to_delete) piggyback::pb_release_delete(repo = repo, tag = old_tag)
  } else {
    message("No old releases deleted.")
  }
}
