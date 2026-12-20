devtools::load_all()

root <- "D:/_packages/warcexample/data-raw/delini-v010"

wacz_file <- file.path(
  root,
  "dēliņi-collection-v010.wacz"
)

# Define persistent working directories.

working_dir <- file.path(
  "data-raw",
  "delini-v010-recovered"
)

wacz_dir <- file.path(working_dir, "wacz")
content_dir <- file.path(working_dir, "warc")

# Extract the archival package.

wacz_dir <- extract_wacz(
  file = wacz_file,
  destination = wacz_dir
)

warc_file <- file.path(
  wacz_dir,
  "archive",
  "data.warc.gz"
)

# Recover the captured content.

resources <- extract_warc_content(
  file = warc_file,
  destination = content_dir
)

content_dir <- normalizePath(
  content_dir,
  winslash = "/"
)

# Preserve the extraction inventory.

write.csv(
  resources,
  file.path(working_dir, "inventory.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Review the extraction inventory.

dim(resources)
names(resources)

table(resources$record_type)
table(resources$media_type)
table(resources$status_line, useNA = "ifany")

View(resources)

# Review the contextual arrangement.

dir(content_dir, recursive = TRUE)

resources[
  ,
  c("relative_path", "media_type", "bytes")
]

# Compare extracted byte lengths with filesystem observations.

stopifnot(
  all(file.exists(resources$path)),
  all(file.size(resources$path) == resources$bytes)
)

# Inspect the recovered HTML documents.

html <- resources[
  grepl("^text/html", resources$media_type),
]

View(html)

# Inspect supplementary visual representations.

resources[
  resources$record_type == "resource",
  c("target_uri", "media_type", "bytes")
]

# Inspect captured HTTP responses.

resources[
  resources$record_type == "response",
  c("target_uri", "media_type", "status_line")
]

# Identify repeated target URIs.

resources |>
  dplyr::count(target_uri, sort = TRUE) |>
  dplyr::filter(n > 1)

# Open the persistent working directory in Windows Explorer.

shell.exec(normalizePath(working_dir))

# Open the recovered website.

homepage <- file.path(
  content_dir,
  "content",
  "demo.reprex.nl",
  "collections",
  "delini",
  "index.html"
)

browseURL(homepage)
