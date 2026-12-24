devtools::load_all()

source_dir <- paste0(
  "D:/_packages/warcexample/",
  "website/delini-minimal"
)

base_uri <- "https://demo.reprex.nl/collections/delini-minimal/"

relative_paths <- c(
  "index.html",
  "about.html",
  "style.css",
  "assets/farmhouse.jpg"
)

resources <- data.frame(
  file = file.path(source_dir, relative_paths),
  target_uri = paste0(base_uri, relative_paths),
  media_type = c(
    "text/html",
    "text/html",
    "text/css",
    "image/jpeg"
  )
)

stopifnot(all(file.exists(resources$file)))

dir.create("temp", showWarnings = FALSE)

archive <- write_warc(
  file = tempfile(
    "delini-minimal-",
    tmpdir = "temp", fileext = ".warc"
  ),
  resources = resources,
  description = "Dēliņi minimal local resource packaging"
)


inspect_archive(archive)

observation <- observe_warc(archive)
length(observation$records)

verification <- verify_warc(archive)
verification

recovered <- extract_warc_content(
  archive,
  destination = tempfile("delini-recovered-", tmpdir = "temp")
)

comparison <- merge(
  resources,
  recovered,
  by = "target_uri",
  all = TRUE,
  suffixes = c("_original", "_recovered")
)

sha256 <- function(paths) {
  vapply(paths, function(path) {
    if (is.na(path) || !file.exists(path)) {
      return(NA_character_)
    }

    digest::digest(path, algo = "sha256", file = TRUE)
  }, character(1))
}

comparison$original_hash <- sha256(comparison$file)
comparison$recovered_hash <- sha256(comparison$path)

comparison$identical <- with(
  comparison,
  original_hash == recovered_hash
)

comparison[, c(
  "target_uri", "bytes", "identical"
)]

stopifnot(
  nrow(comparison) == nrow(resources),
  all(comparison$identical)
)
