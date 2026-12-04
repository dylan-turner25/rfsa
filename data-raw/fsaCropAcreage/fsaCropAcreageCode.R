
# clear all output
rm(list=ls(all=T))

# load libraries
library(tidyverse)
library(arrow)

# set working directory
setwd("./data-raw/fsaCropAcreage")

# create sub-directories if they don't already exists
dir.create(paste0("./Cleaned_Data")) # to store cleaned data
dir.create(paste0("./Raw_Data")) # to store raw data

# set timeout (i.e. howlong R will try to download a file before aborting)
options(timeout = max(300, getOption("timeout")))

# Define release years to download. January releases contain the previous crop year.
start_year <- 2012
end_year <- as.numeric(substr(Sys.Date(),1,4)) # automatically set to current year

# load excel file with acreage urls
acreage_urls <- readxl::read_xlsx("./fsa_acreage_urls.xlsx")

# convert file release dates to `date` format
acreage_urls$date <- as.Date(acreage_urls$date, origin = "1970-01-01")

# remove any missing observations (there should't be any)
acreage_urls <- acreage_urls %>% na.omit() %>% distinct()

# Update relative legacy paths, preserving complete URLs (including the intact
# September 2012 archive on USDA's legacy host).
acreage_urls$url <- gsub("^/Assets/USDA-FSA-Public/usdafiles/NewsRoom/eFOIA/crop-acre-data/zips/+[0-9]+-crop-acre-data/","https://www.fsa.usda.gov/sites/default/files/documents/",acreage_urls$url)

# add prefix to urls (this can be updated if it ever chagnes)
#acreage_urls$url <- paste0("https://www.fsa.usda.gov",acreage_urls$url)

# remove urls that aren't in the range of start_year to end_year
acreage_urls <- acreage_urls %>% filter(year >= start_year, year <= end_year)


# download the raw data using the urls from the loaded acreage url file

# loop over each element of the above list and download the data
for(i in 1:nrow(acreage_urls)){
  # if there is already a file in the `Raw_Data` file corresponding to the url, skip and don't download
  if(! gsub("-","_",paste0("FSA_Acre_",acreage_urls$date[i],".zip")) %in% list.files(path="./Raw_Data")){
    download.file(paste0(acreage_urls$url[i]),destfile=paste0("./Raw_Data/","FSA_Acre_",gsub("-","_",acreage_urls$date[i]),".zip"),mode="wb")
  }
}


# the download files are .zip files and need to be extracted
acreage_urls$file_name <- NA
for(i in 1:nrow(acreage_urls)){

  # if a corresponding clean file already exists for the zip file, skip it
  if(!paste0("fsa_acres_",gsub("-","_",acreage_urls$date[i]),".rds") %in% list.files("./Cleaned_Data")){

    # set up a temporary directory to extract the .zip files to
    zip_files <- tempdir()

    zip_return <-  unzip(paste0("./Raw_Data/FSA_Acre_",
                   gsub("-","_",acreage_urls$date[i]),".zip"),
            exdir=zip_files,overwrite=T)

    # store the location of the temporary file in the acreage urls data frame
    acreage_urls$file_name[i] <- zip_return

  }

}

# download the intended use codes
# Not necessary, but may be helpful to reference.
# can be wrapped in a try statement since failure isn't critical
if(!file.exists("./Raw_Data/intended_use_codes.pdf")) try({
  download.file("https://www.fsa.usda.gov/sites/default/files/documents/intended_use_codes.pdf",
                destfile=paste0("./Raw_Data/","intended_use_codes.pdf"),mode="wb")
})


# loop over each release date and load and clean the corresponding file
for(i in unique(acreage_urls$date)){

  # if a corresponding clean file already exists, skip
  if(!(paste0("fsa_acres_",gsub("-","_",as.Date(i)),".rds") %in% list.files("./Cleaned_Data"))){

    # load the meta data (i.e. the data stored in the acreage_urls file)
    meta_data <- acreage_urls[which(acreage_urls$date == i),]
    if(nrow(meta_data) > 1){
      stop("meta_data has more than 1 row")
    }

    # extract the year (corresponding to the acreage data, not the file release year)
    year <- meta_data$year
    if(meta_data$month == 1){
      year <- year - 1 # adjust to previous year if month is january
    }

    # Reject a workbook from the wrong crop year before assigning release metadata.
    if(!grepl(paste0("(^|[^0-9])", year, "_fsa_acres"), basename(meta_data$file_name), ignore.case = TRUE)){
      stop("Workbook crop year does not match release metadata: ", meta_data$file_name)
    }

    # load the acreage file
    acres <- as.data.frame(readxl::read_excel(meta_data$file_name, sheet = "county_data"))

    # check to make sure colnames are not in the first row, load again skipping first row
    if(grepl("state", tolower(acres[1,1]))){
      acres <- as.data.frame(readxl::read_excel(meta_data$file_name, sheet = "county_data", skip = 1))
    }

    # clean the column names
    names(acres) <- gsub("state_fsa_code","State Code",names(acres))
    names(acres) <- gsub("county_fsa_code","County Code",names(acres))
    names(acres) <- tolower(gsub(" ","_",names(acres)))
    names(acres) <- gsub("crop_codes","crop_code",names(acres))
    names(acres) <- gsub("state_county_code","fips",names(acres))
    # FSA misspelled this header in September/October 2012 and January 2013.
    names(acres)[names(acres) == "failded_acres"] <- "failed_acres"

    # The 2012 files use literal NULL for missing types. Normalize before the
    # crop-name fallback so labels such as COTTON- Upland retain their type.
    acres$crop_type[toupper(trimws(acres$crop_type)) %in% "NULL"] <- NA_character_

    # clean the state and county codes
    acres$state_cd <- stringr::str_pad(as.numeric(as.character(acres$state_code)),2,pad="0")
    acres$county_cd <- stringr::str_pad(as.numeric(as.character(acres$county_code)),3,pad="0")

    # record the crop year
    acres$crop_yr <- year

    # record the release date
    acres$release_date <- meta_data$date
    acres$release_month <- meta_data$month
    acres$release_year <- meta_data$year
    acres$release_day <- meta_data$day

    # enforce column data types
    for(c in c("state_code","county_code","crop_code","fips","planted_acres",
               "volunteer_acres","failed_acres","prevented_acres",
               "not_planted_acres",
               "planted_and_failed_acres","state_cd","county_cd","crop_yr",
               "release_month","release_year","release_day")){
      acres[,c] <- as.numeric(acres[,c])
    }
    acres$release_date <- as.Date(acres$release_date)

    # save the cleaned file
    saveRDS(acres,paste0("./Cleaned_Data","/fsa_acres_",gsub("-","_",meta_data$date),".rds"))
    }

   message("Cleaning acreage file released on: ", as.Date(i))

  }


# prepare a version that comtains just the covered commodities -----------------------------------------

# combine into a single fsaCropAcreage dataset
fsaCropAcreage <- NULL
fsaCropAcreage <- list.files(paste0("./Cleaned_Data"),
                             pattern = ".rds",
                             full.names = T) %>%
  map(readRDS) %>%
  bind_rows()

# drop blank padding rows (some workbooks run to Excel's row limit). These have
# no fips and no crop; real rows have at least one (Puerto Rico 2019 lacks fips,
# some 2026 in-season rows lack a crop name).
blank_rows <- is.na(fsaCropAcreage$fips) & is.na(fsaCropAcreage$crop)
stopifnot(sum(suppressWarnings(as.numeric(fsaCropAcreage$planted_acres[blank_rows])),
              na.rm = TRUE) == 0)
fsaCropAcreage <- fsaCropAcreage[!blank_rows, ]


# get a vector of covered commodities
data("fsaPlcYields")
covered_commodities <- unique(fsaPlcYields$crop)

# add a few more crops needed for other programs
expanded_covered_commodities <- c(covered_commodities,
                           "alfalfa",
                           "millet",
                           "rye",
                           "triticale",
                           "dry beans"
                         )

# apply any final cleaning operations

# enforce common column naming conventions
colnames(fsaCropAcreage) <- gsub("_code","_cd",colnames(fsaCropAcreage))
colnames(fsaCropAcreage) <- gsub("_year","_yr",colnames(fsaCropAcreage))

# remove duplicated column names
fsaCropAcreage <- fsaCropAcreage[,!duplicated(colnames(fsaCropAcreage))]

# convert columns to numeric where appropriate
for(k in seq_len(ncol(fsaCropAcreage))){

  if(!"Date" %in% class(fsaCropAcreage[,k])){

  # check to see how many NA values are in the column
  old_na_count <- sum(is.na(fsaCropAcreage[,k]))

  # convert the column to numeric
  temp <- as.numeric(fsaCropAcreage[,k])

  # check to see how many NA values there are after conversion to numeric
  new_na_count <- sum(is.na(temp))

  test <-  data.frame(is.na(fsaCropAcreage[,k]),is.na(temp))

  # check to ensure the new_na_count is not greater than the old_na_count
  # which represents a loss of information during conversion. If there was
  # no loss of information, proceed with storing the converted column in the
  # fsaCropAcreage data frame
  if(new_na_count == old_na_count){
    fsaCropAcreage[,k] <- temp
  }

  }
}

# create a current release column
fsaCropAcreage <- fsaCropAcreage %>%
  group_by(crop_yr) %>%
  mutate(current_release = release_date == max(release_date)) %>%
  ungroup()


## handle crop and type names  ------------------------------------------------------------------------
# rename crop type fsa_crop_type
colnames(fsaCropAcreage)[which(colnames(fsaCropAcreage) == "crop_type" )] <- "fsa_crop_type"

# extract crop types that are embedded in the crop names
# First check if there's a delimiter, then extract the part after it
fsaCropAcreage$fsa_crop_type2 <- ifelse(grepl("[,-]", fsaCropAcreage$crop),
                                        trimws(gsub("^[^,-]*[,-]", "", fsaCropAcreage$crop)),
                                        NA_character_)
# Clean the crop column to remove everything after comma or hyphen
fsaCropAcreage$crop <- trimws(gsub("[,-].*$", "", fsaCropAcreage$crop))

# If fsa_crop_type is NA, use fsa_crop_type2
fsaCropAcreage$fsa_crop_type <- ifelse(is.na(fsaCropAcreage$fsa_crop_type),
                                       fsaCropAcreage$fsa_crop_type2,
                                       fsaCropAcreage$fsa_crop_type)

# remove fsa_crop_type2
fsaCropAcreage <- fsaCropAcreage %>% select(-fsa_crop_type2)

# final cleaning
fsaCropAcreage$fsa_crop_type <- tolower(trimws(fsaCropAcreage$fsa_crop_type))

# crop names to lower
fsaCropAcreage$crop <- tolower(trimws(fsaCropAcreage$crop))

# manual adjustments
# Rice
rice_sweet_idx <- fsaCropAcreage$crop %in% "rice  sweet"
fsaCropAcreage$crop[rice_sweet_idx] <- "rice"
fsaCropAcreage$fsa_crop_type[rice_sweet_idx] <- "sweet"

idx <- fsaCropAcreage$fsa_crop_type %in% c("medium grain", "short grain")
fsaCropAcreage$crop[idx] <- "rice"
fsaCropAcreage$fsa_crop_type[idx] <- "short/medium grain"

idx <- fsaCropAcreage$fsa_crop_type %in% c("temporate japonica")
fsaCropAcreage$crop[idx] <- "rice"
fsaCropAcreage$fsa_crop_type[idx] <- "temperate japonica"

# calculates the percentage of rice acres that aren't long grain, short/medium grain, or temperate japonica
idx <- !(fsaCropAcreage$fsa_crop_type %in% c("long grain", "short/medium grain", "temperate japonica")) & fsaCropAcreage$crop %in% "rice"
sum(fsaCropAcreage$planted_acres[idx], na.rm = TRUE) / sum(fsaCropAcreage$planted_acres[fsaCropAcreage$crop %in% "rice"], na.rm = TRUE)

# drop these rows (less than 1% of rice acres)
fsaCropAcreage <- fsaCropAcreage[!idx, ]
stopifnot(!anyNA(fsaCropAcreage$crop_yr), !anyNA(fsaCropAcreage$release_date))

# Cotton
cotton_els_idx <- fsaCropAcreage$crop %in% "cotton  els"
fsaCropAcreage$crop[cotton_els_idx] <- "cotton"
fsaCropAcreage$fsa_crop_type[cotton_els_idx] <- "extra long staple"
fsaCropAcreage$fsa_crop_type <- gsub("els","extra long staple",fsaCropAcreage$fsa_crop_type)

idx <- fsaCropAcreage$crop %in% "cotton  upland"
fsaCropAcreage$crop[idx] <- "cotton"
fsaCropAcreage$fsa_crop_type[idx] <- "upland"

#View(distinct(fsaCropAcreage %>% filter(grepl("cotton",crop)) %>% select(crop, fsa_crop_type,intended_use)))

# chickpeas
# if fsa_crop_type contains "garbanzo" set crop to "chickpeas"
idx <- grepl("garbanzo", fsaCropAcreage$fsa_crop_type)
fsaCropAcreage$crop[idx] <- "chickpeas"
# if crop is "chickpeas" and fsa_crop_type contains "small" set fsa_crop_type to "small"
fsaCropAcreage$fsa_crop_type[idx & grepl("small|sm", fsaCropAcreage$fsa_crop_type)] <- "small"
# if crop is "chickpeas" and fsa_crop_type contains "large" set fsa_crop_type to "large"
fsaCropAcreage$fsa_crop_type[idx & grepl("large|lg", fsaCropAcreage$fsa_crop_type)] <- "large"
fsaCropAcreage$fsa_crop_type[idx & grepl("green", fsaCropAcreage$fsa_crop_type)] <- "small"

# dry peas
# if crop is "peas" and intended use contains "Dry Edible" set crop to "dry peas"
idx <- grepl("peas", fsaCropAcreage$crop) & grepl("dry edible", fsaCropAcreage$intended_use, ignore.case = TRUE)
fsaCropAcreage$crop[idx] <- "dry peas"

# dry beans
# if crop is "beans" and intended use contains "Dry Edible" set crop to "dry beans"
idx <- grepl("beans", fsaCropAcreage$crop) & grepl("dry edible", fsaCropAcreage$intended_use, ignore.case = TRUE)
fsaCropAcreage$crop[idx] <- "dry beans"

# grain sorghum
idx <- grepl("sorghum", fsaCropAcreage$crop) & grepl("grain", fsaCropAcreage$intended_use, ignore.case = TRUE)
fsaCropAcreage$crop[idx] <- "grain sorghum"

# flax
idx <- grepl("flax", fsaCropAcreage$crop) & grepl("seed", fsaCropAcreage$intended_use, ignore.case = TRUE)
fsaCropAcreage$crop[idx] <- "flaxseed"

# sunflower
idx <- grepl("sunflower", fsaCropAcreage$crop)
fsaCropAcreage$crop[idx] <- "sunflower"

# cleaning invalid NA values
fsaCropAcreage$intended_use <- gsub("Blank",NA,fsaCropAcreage$intended_use)
fsaCropAcreage$fsa_crop_type <- gsub("null",NA,fsaCropAcreage$fsa_crop_type)

# create a covered commodity indicator
fsaCropAcreage$covered_commodity <- F
fsaCropAcreage$covered_commodity[which(fsaCropAcreage$crop %in% covered_commodities)] <- T

# export all releases before restricting the bundled datasets to current rows
dir.create("./output", showWarnings = FALSE)
fsaCropAcreage <- fsaCropAcreage %>% arrange(crop_yr, release_date, fips)
saveRDS(fsaCropAcreage, "./output/fsaCropAcreage.rds", compress = "xz")

fsaCropAcreage <- fsaCropAcreage %>% filter(current_release == T)

# create a dataframe tracking the share of covered commodities by crop year to total acres
covered_commodity_share <- fsaCropAcreage %>%
  group_by(crop_yr,state_cd,county_cd, fips) %>%
  summarize(total_planted_acres = sum(planted_acres, na.rm = TRUE),
            cc_planted_acres = sum(planted_acres[which(covered_commodity == T)], na.rm = TRUE)) %>%
  mutate(cc_planted_share = cc_planted_acres / total_planted_acres)

# convert the data to a tibble
fsaCoveredCommodityShares <- dplyr::as_tibble(covered_commodity_share)

# use the county level file in the package data folder
usethis::use_data(fsaCoveredCommodityShares, overwrite = TRUE)


# filter to expanded commodities only for the rest of the script
fsaCropAcreage <- fsaCropAcreage %>% filter(crop %in% expanded_covered_commodities)

# for commodities where type doesn't matter, set type to NA
fsaCropAcreage$fsa_crop_type[which(!fsaCropAcreage$crop %in% c("rice","chickpeas","cotton"))] <- NA


if(interactive()) View(distinct(fsaCropAcreage %>% select(crop, fsa_crop_type)))

# filter to neccesary columns and apply some more cleaning opperations
fsaCropAcreage <- fsaCropAcreage %>%
  select(fips,state,county,crop,fsa_crop_type,irrigation_practice,
         planted_acres,volunteer_acres,failed_acres,prevented_acres,
         not_planted_acres,planted_and_failed_acres,
         crop_yr,intended_use) %>%
  mutate(county = str_to_title(county),
         state = str_to_title(state)) %>%
  rename(crop_type = fsa_crop_type) %>%
  group_by(fips,state,county,crop,crop_type,irrigation_practice,crop_yr,intended_use) %>%
  summarize(across(c(planted_acres,volunteer_acres,failed_acres,prevented_acres,
                     not_planted_acres,planted_and_failed_acres), ~ sum(.x, na.rm = TRUE)),
            .groups = "drop")



# handle crop and type codes  ------------------------------------------------------------------------

# add rma crop codes
fsaCropAcreage$rma_crop_code <- unlist(lapply(fsaCropAcreage$crop, assign_rma_cc))

# add rma type codes where applicable
fsaCropAcreage$rma_type_code <- unlist(lapply(paste(fsaCropAcreage$crop,fsaCropAcreage$crop_type), extract_crop_type, rma_code = TRUE))

# export the final fsaCropAcreage for covered commodities dataset -----------------------------------------

if(interactive()) View(distinct(fsaCropAcreage %>% select(crop, crop_type, rma_crop_code, rma_type_code)))

# convert the data to a tibble
fsaCropAcreageCC <- dplyr::as_tibble(fsaCropAcreage)

# use the aggregated file in the package data folder
saveRDS(fsaCropAcreageCC, file = "./fsaCropAcreageCC.rds")

# use the county level file in the package data folder
usethis::use_data(fsaCropAcreageCC, overwrite = TRUE)




