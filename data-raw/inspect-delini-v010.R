# Dēliņi v0.1.0: reference experiment for WACZ and WARC reading.
# This is deliberately a sequential, fixture-specific development script.
# Observe declarations, independently verify bytes, then recover a payload.
# Never modify the source archive. Temporary outputs remain available for
# inspection until the R session ends. No network access is required.

root <- "D:/_packages/warcexample/data-raw/delini-v010"
wacz_file <- file.path(root, "dēliņi-collection-v010.wacz")

# 1. Observe the package ---------------------------------------------------
# Future responsibility: observe_wacz(). ZIP inventory is declared metadata,
# not yet independent evidence of the extracted resources.

for (package in c("jsonlite", "dplyr", "digest")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Required package missing: ", package, call. = FALSE)
  }
}
if (!file.exists(wacz_file) || dir.exists(wacz_file)) {
  stop("WACZ file not found: ", wacz_file, call. = FALSE)
}
package_size <- file.size(wacz_file)
if (is.na(package_size) || package_size <= 0) {
  stop("WACZ file is empty or unreadable.", call. = FALSE)
}
message("[Observe] WACZ size: ", package_size, " bytes.")
inventory <- utils::unzip(wacz_file, list = TRUE)
print(inventory)
required_paths <- c("datapackage.json", "datapackage-digest.json",
                    "pages/pages.jsonl", "archive/data.warc.gz",
                    "indexes/index.cdx")
if (!all(required_paths %in% inventory$Name)) {
  stop("Expected ZIP members are missing.", call. = FALSE)
}
# Restrict extraction to this known fixture layout. This is not a general
# safe ZIP extractor for arbitrary, potentially hostile archives.
if (anyDuplicated(inventory$Name) ||
    !setequal(inventory$Name, required_paths)) {
  stop("Unexpected or duplicate ZIP members.", call. = FALSE)
}
message("[Observe] Found all five expected ZIP members.")

# 2. Extract into temporary storage ---------------------------------------
# Future responsibility: extract_wacz(). Do not overwrite source files.

wacz_dir <- tempfile(pattern = "wacz-", tmpdir = tempdir())
if (!dir.create(wacz_dir)) {
  stop("Cannot create extraction directory.", call. = FALSE)
}
utils::unzip(zipfile = wacz_file, files = required_paths, exdir = wacz_dir)
if (!all(file.exists(file.path(wacz_dir, required_paths)))) {
  stop("Extraction incomplete.", call. = FALSE)
}
message("[Extract] Five members extracted to: ", wacz_dir)

# 3. Read package metadata ------------------------------------------------
# Future responsibility: observe_wacz(). Preserve the original declarations.

package_path <- file.path(wacz_dir, "datapackage.json")
datapackage <- jsonlite::fromJSON(package_path)
resources <- datapackage$resources
if (!is.data.frame(resources) ||
    !all(c("path", "bytes", "hash") %in% names(resources))) {
  stop("Missing resource metadata.", call. = FALSE)
}
expected_resources <- c("pages/pages.jsonl", "archive/data.warc.gz",
                        "indexes/index.cdx")
if (anyNA(resources$path) || anyDuplicated(resources$path) ||
    !setequal(resources$path, expected_resources)) {
  stop("Unexpected resource declarations.", call. = FALSE)
}
if (!is.numeric(resources$bytes) || anyNA(resources$bytes) ||
    any(!is.finite(resources$bytes) | resources$bytes < 0 |
        resources$bytes != floor(resources$bytes))) {
  stop("Invalid declared resource sizes.", call. = FALSE)
}
if (anyNA(resources$hash) ||
    !all(grepl("^sha256:[0-9a-f]{64}$", resources$hash))) {
  stop("Unsupported or malformed resource digest.", call. = FALSE)
}
message("[Observe] Manifest declares ", nrow(resources), " resources.")

datapackage_digest <- jsonlite::fromJSON(
  file.path(wacz_dir, "datapackage-digest.json")
)
if (!identical(datapackage_digest$path, "datapackage.json")) {
  stop("Unexpected manifest digest target.", call. = FALSE)
}

# 4. Verify manifest and constituent resources ----------------------------
# Future responsibility: verify_wacz(). Hash the original file bytes, not
# reserialised JSON or R objects. Matching hashes do not establish trust.

observed_package_hash <- paste0("sha256:", digest::digest(
  package_path, algo = "sha256", file = TRUE
))
package_hash_valid <- identical(observed_package_hash, datapackage_digest$hash)
if (!package_hash_valid) {
  stop("Data Package digest mismatch.", call. = FALSE)
}
message("[Verify] Data Package SHA-256 matches.")
signed_hash_consistent <- identical(datapackage_digest$hash,
                                    datapackage_digest$signedData$hash)
if (!signed_hash_consistent) {
  stop("Signed hash declaration is missing or inconsistent.", call. = FALSE)
}
message("[Verify] Signed hash declaration matches; signature NOT verified.")

resource_paths <- file.path(wacz_dir, resources$path)
resources$observed_bytes <- file.size(resource_paths)
resources$size_valid <- resources$bytes == resources$observed_bytes
if (!isTRUE(all(resources$size_valid))) {
  stop("Resource size mismatch: ", paste(resources$path[
    is.na(resources$size_valid) | !resources$size_valid], collapse = ", "),
    call. = FALSE)
}
message("[Verify] All declared resource sizes match.")
resources$observed_hash <- vapply(resource_paths, function(path) {
  paste0("sha256:", digest::digest(path, algo = "sha256", file = TRUE))
}, FUN.VALUE = character(1), USE.NAMES = FALSE)
resources$hash_valid <- resources$hash == resources$observed_hash
if (!isTRUE(all(resources$hash_valid))) {
  stop("Resource digest mismatch: ", paste(resources$path[
    is.na(resources$hash_valid) | !resources$hash_valid], collapse = ", "),
    call. = FALSE)
}
message("[Verify] All ", nrow(resources), " resource SHA-256 digests match.")
print(resources)

# 5. Read the page inventory ----------------------------------------------
# Future responsibility: read_wacz_pages(). The first JSONL line describes
# the inventory; subsequent lines describe pages. A final newline is not
# required by this experimental reader. Page metadata is declared evidence.

page_lines <- readLines(file.path(wacz_dir, "pages", "pages.jsonl"),
                        encoding = "UTF-8", warn = FALSE)
if (length(page_lines) < 2L) {
  stop("Page inventory is empty or contains metadata only.", call. = FALSE)
}
page_metadata <- jsonlite::fromJSON(page_lines[1])
if (!identical(page_metadata$format, "json-pages-1.0")) {
  stop("Unexpected page inventory format.", call. = FALSE)
}
pages <- dplyr::bind_rows(lapply(page_lines[-1], jsonlite::fromJSON))
base_url <- "https://demo.reprex.nl/collections/delini/"
expected_urls <- paste0(base_url, c("", "collection/", "changelog.html", "legal.html"))
if (nrow(pages) != 4L || !setequal(pages$url, expected_urls)) {
  stop("Page inventory differs from the four intended fixture pages.", call. = FALSE)
}
message("[Observe] All four intended pages are declared in the inventory.")
print(pages)

# 6. Read the CDXJ index --------------------------------------------------
# Future responsibility: read_cdxj(). Despite the .cdx extension, this
# fixture uses URL key, timestamp and JSON. Preserve timestamp as character.
# Split only the first two fields; do not reconstruct or modify JSON text.

cdx_lines <- readLines(file.path(wacz_dir, "indexes", "index.cdx"),
                       encoding = "UTF-8", warn = FALSE)
if (length(cdx_lines) != 88L) {
  stop("Expected 88 CDXJ entries in this fixture.", call. = FALSE)
}
cdx <- dplyr::bind_rows(lapply(seq_along(cdx_lines), function(i) {
  parts <- regmatches(cdx_lines[i], regexec(
    "^([^ ]+) +([^ ]+) +(.+)$", cdx_lines[i]
  ))[[1]]
  if (length(parts) != 4L) {
    stop("Malformed CDXJ line: ", i, call. = FALSE)
  }
  entry <- jsonlite::fromJSON(parts[4])
  entry$urlkey <- parts[2]
  entry$timestamp <- parts[3]
  entry
}))
required_columns <- c("urlkey", "timestamp", "url", "digest", "mime",
                      "offset", "length", "recordDigest", "status", "filename")
if (!all(required_columns %in% names(cdx))) {
  stop("Expected CDXJ columns missing.", call. = FALSE)
}
cdx <- dplyr::relocate(cdx, urlkey, timestamp, url)
message("[Observe] Parsed ", nrow(cdx), " CDXJ entries.")
dplyr::glimpse(cdx)

# 7. Retrieve one indexed compressed record -------------------------------
# Future responsibility: read_warc_record(). CDXJ offsets are zero-based
# compressed file offsets; R raw vector indices are one-based.
# Select the known homepage response, not an arbitrary binary or revisit.

record <- cdx[1, ]
if (!identical(record$url, base_url) || !identical(record$mime, "text/html") ||
    !isTRUE(record$status == 200) || !identical(record$filename, "data.warc.gz")) {
  stop("First indexed record is not the expected homepage response.", call. = FALSE)
}
warc_file <- file.path(wacz_dir, "archive", record$filename)
if (!is.numeric(record$offset) || !is.numeric(record$length) ||
    !isTRUE(is.finite(record$offset) && is.finite(record$length) &&
            record$offset >= 0 && record$length > 0 &&
            record$offset == floor(record$offset) &&
            record$length == floor(record$length) &&
            record$offset + record$length <= file.size(warc_file))) {
  stop("Invalid indexed byte range.", call. = FALSE)
}
con <- file(warc_file, open = "rb")
compressed_record <- tryCatch({
  seek(con, where = record$offset, origin = "start")
  readBin(con, what = "raw", n = record$length)
}, finally = close(con))
if (length(compressed_record) != record$length) {
  stop("Short read of compressed WARC record.", call. = FALSE)
}
message("[Read] Retrieved ", length(compressed_record), " compressed bytes.")
record_bytes <- memDecompress(compressed_record, type = "gzip")
if (length(record_bytes) < 8L ||
    !identical(rawToChar(record_bytes[1:8]), "WARC/1.1")) {
  stop("Expected WARC/1.1 record.", call. = FALSE)
}
message("[Read] Decompressed ", length(record_bytes), " WARC bytes.")

# 8. Separate WARC header and content block -------------------------------
# Future responsibility: parse_warc_record(). Search for CRLF CRLF in raw
# bytes. Never convert an entire record to text: its block may be binary.

separator <- as.raw(c(13, 10, 13, 10))
boundary <- grepRaw(separator, record_bytes, fixed = TRUE)
if (length(boundary) != 1L || boundary <= 1L) {
  stop("WARC header delimiter missing.", call. = FALSE)
}
warc_header <- rawToChar(record_bytes[seq_len(boundary - 1L)])
header_lines <- strsplit(warc_header, "\r\n", fixed = TRUE)[[1]]
# A small local helper for singleton fields. Case-insensitive field names;
# reject missing or repeated fields rather than silently choosing one.
header_value <- function(lines, field) {
  prefix <- paste0("^", field, ":")
  matches <- grep(prefix, lines, value = TRUE, ignore.case = TRUE)
  if (length(matches) != 1L) {
    stop("Expected exactly one header field: ", field, call. = FALSE)
  }
  trimws(sub(prefix, "", matches, ignore.case = TRUE))
}
content_length_text <- header_value(header_lines, "Content-Length")
if (!grepl("^[0-9]+$", content_length_text)) {
  stop("Invalid WARC Content-Length.", call. = FALSE)
}
content_length <- as.numeric(content_length_text)
block_start <- boundary + length(separator)
block_end <- block_start + content_length - 1
if (!is.finite(content_length) || content_length <= 0 ||
    block_end > length(record_bytes)) {
  stop("WARC content block is truncated or invalid.", call. = FALSE)
}
warc_block <- record_bytes[seq.int(block_start, length.out = content_length)]
# WARC records end with two CRLF sequences after the content block.
if (length(record_bytes) != block_end + 4L ||
    !identical(tail(record_bytes, 4L), separator)) {
  stop("Unexpected WARC record terminator.", call. = FALSE)
}
if (!identical(header_value(header_lines, "WARC-Type"), "response") ||
    !identical(header_value(header_lines, "WARC-Target-URI"), record$url)) {
  stop("WARC type or target URI differs from expected response.", call. = FALSE)
}
message("[Parse] WARC content block: ", length(warc_block), " bytes.")
cat(warc_header, "\n")

# 9. Verify WARC block digest ---------------------------------------------
# Future responsibility: verify_warc_record(). Hash only the declared block,
# excluding WARC headers and trailing record delimiters.

observed_block_digest <- paste0("sha256:", digest::digest(
  warc_block, algo = "sha256", serialize = FALSE
))
declared_block_digest <- header_value(header_lines, "WARC-Block-Digest")
if (!identical(observed_block_digest, declared_block_digest)) {
  stop("WARC block digest mismatch.", call. = FALSE)
}
message("[Verify] WARC block SHA-256 matches.")

# 10. Separate HTTP headers and payload -----------------------------------
# Future responsibility: parse_http_message(). This fixture contains an
# already decoded HTML response with Content-Length. Transfer-encoded and
# content-encoded responses need separate handling in a general reader.

http_boundary <- grepRaw(separator, warc_block, fixed = TRUE)
if (length(http_boundary) != 1L || http_boundary <= 1L) {
  stop("HTTP header delimiter missing.", call. = FALSE)
}
http_header <- rawToChar(warc_block[seq_len(http_boundary - 1L)])
http_lines <- strsplit(http_header, "\r\n", fixed = TRUE)[[1]]
if (!grepl("^HTTP/1\\.1 200( |$)", http_lines[1]) ||
    !grepl("^text/html($|;)", header_value(http_lines, "Content-Type"))) {
  stop("Unexpected HTTP status or content type.", call. = FALSE)
}
if (any(grepl("^(Transfer-Encoding|Content-Encoding):", http_lines,
              ignore.case = TRUE))) {
  stop("Encoded HTTP message requires additional handling.", call. = FALSE)
}
payload_start <- http_boundary + length(separator)
if (payload_start > length(warc_block)) {
  stop("Expected a non-empty HTTP payload.", call. = FALSE)
}
payload <- warc_block[seq.int(payload_start, length(warc_block))]
http_length <- header_value(http_lines, "Content-Length")
if (!grepl("^[0-9]+$", http_length) ||
    !isTRUE(as.numeric(http_length) == length(payload))) {
  stop("HTTP payload length mismatch.", call. = FALSE)
}
message("[Parse] HTTP payload: ", length(payload), " bytes; length matches.")
cat(http_header, "\n")

# 11. Verify HTTP payload digest ------------------------------------------
# Compare independently computed bytes with both WARC and CDXJ declarations.
# Normalise only the algorithm spelling, not the underlying digest value.

observed_payload_digest <- paste0("sha256:", digest::digest(
  payload, algo = "sha256", serialize = FALSE
))
declared_payload_digest <- header_value(header_lines, "WARC-Payload-Digest")
if (!identical(observed_payload_digest, declared_payload_digest)) {
  stop("WARC payload digest mismatch.", call. = FALSE)
}
if (!identical(observed_payload_digest, sub("^sha-256:", "sha256:", record$digest))) {
  stop("CDXJ payload digest mismatch.", call. = FALSE)
}
message("[Verify] Payload SHA-256 matches WARC and CDXJ declarations.")

# 12. Materialise and independently verify the recovered file -------------
# Future responsibility: extract_warc_payload(). Use writeBin(), not
# writeLines(), to avoid newline or character encoding transformations.

recovered_dir <- tempfile(pattern = "recovered-", tmpdir = tempdir())
if (!dir.create(recovered_dir)) {
  stop("Cannot create recovery directory.", call. = FALSE)
}
html_file <- file.path(recovered_dir, "index.html")
writeBin(payload, html_file)
if (!isTRUE(file.size(html_file) == length(payload))) {
  stop("Recovered file size mismatch.", call. = FALSE)
}
recovered_digest <- paste0("sha256:", digest::digest(
  html_file, algo = "sha256", file = TRUE
))
if (!identical(recovered_digest, declared_payload_digest)) {
  stop("Recovered file digest mismatch.", call. = FALSE)
}
message("[Recover] Verified HTML file: ", html_file)
message("[Complete] All implemented checks passed for the selected response.")
message("[Scope] Signature, CDXJ recordDigest, remaining records, revisit ",
        "resolution and full collection recovery have NOT been verified.")
