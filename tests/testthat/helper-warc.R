# Construct a minimal WARC resource record with a binary content
# block. Calculate Content-Length from bytes, not characters.
# This fixture generator supports parser testing, not general
# WARC serialisation.

create_warc_record <- function(
    payload,
    version = "1.1",
    record_id = "urn:uuid:00000000-0000-4000-8000-000000000001"
) {
  headers <- c(
    paste0("WARC/", version),
    "WARC-Type: resource",
    paste0("WARC-Record-ID: <", record_id, ">"),
    "WARC-Date: 2026-12-20T12:00:00Z",
    "WARC-Target-URI: https://example.org/resource",
    "Content-Type: application/octet-stream",
    paste0("Content-Length: ", length(payload))
  )

  c(
    charToRaw(paste0(paste(headers, collapse = "\r\n"), "\r\n\r\n")),
    payload,
    as.raw(c(13, 10, 13, 10))
  )
}


create_content_record <- function(
    block,
    record_type,
    target_uri,
    media_type,
    id = 1L
) {
  headers <- c(
    "WARC/1.1",
    paste0("WARC-Type: ", record_type),
    sprintf(
      "WARC-Record-ID: <urn:uuid:00000000-0000-4000-8000-%012d>",
      id
    ),
    "WARC-Date: 2026-12-20T12:00:00Z",
    paste0("WARC-Target-URI: ", target_uri),
    paste0("Content-Type: ", media_type),
    paste0("Content-Length: ", length(block))
  )

  c(
    charToRaw(paste0(paste(headers, collapse = "\r\n"), "\r\n\r\n")),
    block,
    as.raw(c(13, 10, 13, 10))
  )
}
