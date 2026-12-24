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
    "delini-minimal-", tmpdir = "temp", fileext = ".warc"
  ),
  resources = resources,
  description = "Dēliņi minimal local resource packaging"
)
