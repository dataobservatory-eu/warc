#' Write a WARC 1.1 archive
#'
#' Package local digital resources and associated metadata
#' into an uncompressed WARC 1.1 archive.
#'
#' @param file The destination archive path.
#' @param identifier The existing collection identifier as an
#'   absolute IRI. Required when packaging information package
#'   assembly metadata.
#' @param resources A reviewed collection manifest created by
#'   [create_warc_manifest()], or a technical data frame with required
#'   columns `file`, `target_uri` and `media_type`.
#'   Optional technical columns are `record_type`, `record_id`
#'   and `refers_to`.
#' @param description Optional archive description.
#' @param record_date Record creation time as POSIXct.
#'   Defaults to the current time.
#' @param warcinfo_id Optional absolute URI identifying
#'   the archive information record.
#'
#' @return Invisibly, the absolute path of the written archive.
#'
#' @section Supported record types:
#' The writer supports three WARC 1.1 record types:
#' `warcinfo`, `resource` and `metadata`.
#'
#' Writing `request`, `response`, `revisit`, `conversion`
#' and `continuation` records is outside the current
#' writing profile. These restrictions do not apply to
#' archive observation.
#'
#' @details
#' Resources are read from local files without modification.
#' Missing technical record identifiers are generated
#' automatically. Documentary resource identifiers must
#' be supplied in the manifest.
#'
#' Existing destination files are not overwritten.
#' Remote acquisition is not performed by this function.
#'
#' @references
#' ISO 28500:2017, Information and documentation --
#' WARC file format.
#'
#' @seealso [observe_warc()], [verify_warc()]
#' @importFrom uuid UUIDgenerate
#' @importFrom utils packageVersion
#' @export

write_warc <- function(
  file,
  resources,
  description = NULL,
  record_date = Sys.time(),
  warcinfo_id = NULL,
  identifier = NULL
) {
  force(record_date)

  if (!is.character(file) ||
    length(file) != 1L ||
    is.na(file) ||
    !nzchar(file)) {
    stop("Invalid destination path.", call. = FALSE)
  }

  if (file.exists(file)) {
    stop("Destination already exists.", call. = FALSE)
  }

  if (!dir.exists(dirname(file))) {
    stop("Destination directory does not exist.", call. = FALSE)
  }

  # Prepare collection resources and assembly metadata.
  provenance_file <- NULL
  staged_provenance <- NULL

  if (!is.null(attr(resources, "collection_root"))) {
    manifest <- prepare_collection_resources(resources)

    assembly <- file.path(
      attr(resources, "collection_root"),
      "warc_metadata_assembly"
    )

    if (dir.exists(assembly)) {
      validate_description_parameters(identifier = identifier)

      metadata <- prepare_assembly_resources(resources, identifier)

      # Confirm the existing collection identity.
      description_file <- metadata$file[
        basename(metadata$file) == "description.nt"
      ]

      statements <- readLines(description_file, encoding = "UTF-8")

      collection_statement <- paste0(
        "<", identifier, "> ",
        "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type> ",
        "<https://schema.org/Collection> ."
      )

      if (!collection_statement %in% statements) {
        stop("Collection identifier does not match the assembly.",
          call. = FALSE
        )
      }

      provenance_file <- metadata$file[
        basename(metadata$file) == "provenance.nt"
      ]

      staged_provenance <- tempfile(
        "provenance-",
        fileext = ".nt"
      )

      on.exit(unlink(staged_provenance), add = TRUE)

      if (!file.copy(provenance_file, staged_provenance)) {
        stop("Cannot stage assembly provenance.", call. = FALSE)
      }

      metadata$file[
        basename(metadata$file) == "provenance.nt"
      ] <- staged_provenance

      manifest <- rbind(manifest, metadata)
    }
  } else {
    manifest <- resources
  }

  # Validate the technical writing manifest.
  manifest <- prepare_warc_manifest(manifest)
  manifest$file <- validate_warc_sources(manifest)
  manifest <- assign_warc_record_ids(manifest)
  validate_warc_references(manifest)

  if (is.null(warcinfo_id)) {
    warcinfo_id <- paste0("urn:uuid:", UUIDgenerate())
  }

  if (warcinfo_id %in% manifest$record_id) {
    stop("Duplicate archive information record identifier.",
      call. = FALSE
    )
  }

  fields <- c(
    software = paste("warc", packageVersion("warc")),
    format = "WARC File Format 1.1"
  )

  if (!is.null(description)) {
    fields <- c(fields, description = description)
  }

  block <- create_warcinfo_block(fields)

  headers <- create_warcinfo_headers(
    block = block,
    record_id = warcinfo_id,
    record_date = record_date
  )

  # Write the archive.
  con <- base::file(file, open = "wb")
  completed <- FALSE
  connection_open <- TRUE

  on.exit(
    {
      if (connection_open) {
        close(con)
      }
      if (!completed) {
        unlink(file)
      }
    },
    add = TRUE
  )

  write_warc_record(con, headers, block)

  for (i in seq_len(nrow(manifest))) {
    record <- manifest[i, , drop = FALSE]
    current_date <- record_date

    # Finalise provenance immediately before its inclusion.
    if (!is.null(staged_provenance) &&
      i == nrow(manifest)) {
      current_date <- Sys.time()

      finalise_assembly_provenance(
        staged_provenance,
        ended_at = current_date
      )
    }

    write_warc_manifest_record(
      con = con,
      record = record,
      record_date = current_date,
      warcinfo_id = warcinfo_id
    )
  }

  flush(con)
  close(con)
  connection_open <- FALSE

  # Persist finalised provenance after successful archive writing.
  if (!is.null(provenance_file)) {
    if (!file.copy(
      staged_provenance,
      provenance_file,
      overwrite = TRUE
    )) {
      stop("Cannot persist finalised assembly provenance.",
        call. = FALSE
      )
    }
  }

  completed <- TRUE

  invisible(normalizePath(
    file,
    winslash = "/", mustWork = TRUE
  ))
}
