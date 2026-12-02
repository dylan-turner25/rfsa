# FSA 2026 state additional base acres

Run from the **rfsa package root**, in this order (no package install, upload,
or package-data rebuild is involved):

```sh
Rscript --vanilla data-raw/fsaUpdatedBaseAcres/fsa_state_releases/tests_offline.R
Rscript --vanilla data-raw/fsaUpdatedBaseAcres/fsa_state_releases/fetch_state_releases.R
Rscript --vanilla data-raw/fsaUpdatedBaseAcres/fsa_state_releases/parse_state_releases.R
Rscript --vanilla data-raw/fsaUpdatedBaseAcres/fsa_state_releases/crosscheck.R
```

Only the second command uses the network; the orchestrator runs it. Tests use
the supplied HTML/XML fixtures and fake HTTP responses, write scratch files here,
and remove them. Dependencies are base R, `xml2`, `rvest`, and `stringr`.
For an offline rerun on the existing cache, skip the fetch command.

`fetch_state_releases.R` reads `/sitemap.xml` and every page in that index
(36 in the supplied fixture), saving `raw_html/sitemap/index.xml` and
`raw_html/sitemap/page_NNN.xml`. It collects dated news URLs on/after
2026-09-15 using the release date in the URL, regardless of sitemap order or
`lastmod`. It then walks listing pages 0–149 as a secondary source, stopping
after a whole page predates the cutoff. Listings go in
`raw_html/listing/page_NNN.html`. The combined `listing_links.csv` records all
discovered recent links with `source = sitemap|listing|both`; `page` is the
first listing page, or blank for sitemap-only links. Hosts with and without
`www` normalize to canonical `https://www.fsa.usda.gov`, including release
metadata. Candidates have `boosts` (including `boosts` + `agricultural-economy`)
or `safety-net` in their slug, or base acres in their listing title. They go
in `raw_html/<YYYY-MM-DD>_<slug>.html`. The fetcher uses browser-UA
`curl`, a 60-second timeout, two retries, and a one-second pause between all
requests. `fetch_log.csv` appends one row per attempt with HTTP status, bytes,
curl exit status and success (including sitemap requests). Nonempty cached
releases are skipped, independent of host; listings and sitemaps are fetched
anew. Failed downloads, unexpected XML/listing structure, repeated listing
pages and reaching the listing cap before the cutoff cause an error after
the summary. Other sitemap pages and listing discovery still run if one
sitemap request fails, but the run cannot report complete discovery.
Rerun after a request failure; delete an invalid cached release to refetch it.

`parse_state_releases.R` reads only HTML directly inside `raw_html/`, offline.
`state_release_helpers.R` contains the shared HTML, state and number parsers.
The step 4 calibration reader must use
`data-raw/fsaUpdatedBaseAcres/fsa_state_releases/fsa_state_additional_base_2026.csv`
as its input (the stage-1 brief's agreed destination). It includes state abbreviation, two-digit
FIPS, original number text and sentence, release date, canonical FSA URL, and
retrieval date. Retrieval uses the successful fetch-log timestamp, falling back
to the HTML file's UTC modification date for files without a log. The date
field is checked against the dated URL; the URL is the fallback if the release
date field is absent. The release title is also read and required. `parse_note`
records reviewed source anomalies; California's `as_printed` is literally
`$252,246.00`, with `parse_note = "currency symbol in source; treated as acres (typo)"`.
Its precision still comes from the digits. Other currency figures require review.

`base_acre_sentences.csv` audits every relevant sentence, including national
30-million-acre context and general statements without a number. National
context is not assigned to the release's state. A state must be explicitly
named (or abbreviated in capitals) in its count sentence. `unparsed_releases.csv`
records missing figures as `no_state_figure`, plus any specific failure;
`review_required=TRUE` flags ambiguous
numbers, multiple states, multiple state count sentences, or missing metadata.
Those releases contribute no accepted row. Inspect this file before using the
table. The complete quantity phrase before or after “base acres” must contain
one number with a recognized qualifier. Ranges, alternatives, unknown qualifiers
and unsupported wording require manual review; recognizable substrings are
never accepted from those phrases. Conflicting values, precision, qualifiers or
printed resolution for a state stop the parser and remove
the accepted output; `duplicate_state_releases.csv` preserves all repeated
state records. Identical repeated figures retain the first filename's record
with an explicit message. No comparison source ever fills missing FSA figures.
Qualifier identity is case/whitespace normalized; e.g. “nearly” and “about”
remain different qualifiers. Printed resolution is the unit multiplier times
10 to the negative number of decimal places: 1.7 million has resolution
100,000 acres, while 1.70 million has resolution 10,000 acres, even though
the numeric values and precision categories agree. Full-digit decimals also
count for duplicate checks, including exact figures whose interval width is zero.
Full state names match as complete names, longest first: Arkansas is distinct
from Kansas, and West Virginia does not also count as Virginia. Washington,
D.C./DC is excluded. Abbreviations must be whole uppercase tokens in a state
context (“In KS”, “for NC”, or “KS received”); “IN KANSAS” identifies only Kansas.
The sentence's state must agree with the state in the release title/slug;
disagreements between those sources require manual review. A release with
no state in its title and explicit national scope in its body is treated as
national context for sentences without a state, including the September notice.

`crosscheck_arpc_26_states.csv` is a byte-for-byte copy of the cache identified
in the root bug report, taken 2026-12-01. `crosscheck_ifft_45_states.csv`
transcribes that report's map table, preserving `~`, `>`, `K`, `M`, and the five
`n/a` entries. Their printed totals are 27,328,086.62 and 29,948,800 acres.
`crosscheck.R` writes `crosscheck_report.csv`: all 50 states plus totals,
values and printed text for each source, rounding intervals, pairwise
differences, directional interval checks and interval-overlap checks. Its
summary lists missing states and compares totals over shared states. Separate
`parsed_precision`, `arpc_precision`, and `parsed_arpc_precision_disagrees`
columns and a printed summary expose precision differences even when acreage
values match (Oklahoma: exact here, rounded in ARPC). `parsed_coarse_figure`
also carries the review flag into the report. Total
rows sum each source's available coverage; they do not imply matched coverage.

The `precision` column's label `exact` means **“unqualified full-digit value as
published”**, not evidence that the underlying allocation was not rounded.
`coarse_figure = TRUE` flags an exact, positive integer divisible by 1,000,
or an exact integer of at least 10,000 divisible by 100. This conservative
review rule flags Oklahoma (279,000) and Florida (173,600); it changes neither
their `exact` label nor their literal printed text.
Million/thousand counts and K/M are rounded. The explicit qualifier allow-list
is “nearly”, “about”, “approximately”, `~`, “roughly”, “almost” → rounded;
“more than”, “over”, “at least”, `>` → lower_bound. Upper-bound wording
(“no more than”, “fewer than”, “less than”, “up to”, “under”) requires manual
review, as does any other qualifier. For crosschecks, rounding intervals use half the last printed unit
(1.67M: ±5,000; 2M: ±500,000; ~279,000: ±500), unless the ARPC cache supplies
its own halfwidth. Approximation words do not guarantee a mathematical error
bound; these intervals are comparison conventions. Lower bounds have no upper
limit. Totals include rounded counts and lower bounds and are not exact
national allocations. Only the Kansas page and one listing page are available
as real HTML fixtures; the sitemap index/page are real XML fixtures. Tests also
quote the real Washington and Nevada “nearly” sentences and West Virginia's
truncated “24,” count. That incomplete count is rejected, never interpreted
as 24 acres. New Hampshire and the September national notice have no usable
state figure. Changed FSA templates or unfamiliar wording may require review.
This stage does not calibrate county/crop acres or modify any package dataset.
