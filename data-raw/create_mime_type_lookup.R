library(dplyr)

# 1. IANA registry --------------------------------------------------------

iana_files <- list.files(
  path = here::here("data-raw", "media_types", "iana"),
  pattern = "\\.csv$",
  full.names = TRUE
)

iana <- bind_rows(lapply(iana_files, read.csv)) |>
  filter(!is.na(Template), nzchar(Template)) |>
  mutate(
    media_type = tolower(Template),
    category = sub("/.*$", "", media_type)
  )


# 2. MIME package dictionary ----------------------------------------------

mime_map <- tibble(
  extension = names(mime::mimemap),
  media_type = tolower(unname(mime::mimemap)),
  source = "mime"
)


# 3. Debian dictionary ----------------------------------------------------

unix_file <- here::here("data-raw", "media_types", "mime.types")

if (!file.exists(unix_file)) {
  download.file(
    url = paste0(
      "https://salsa.debian.org/debian/media-types/",
      "-/raw/master/mime.types"
    ),
    destfile = unix_file,
    mode = "wb"
  )
}

unix_lines <- readLines(unix_file)
unix_lines <- trimws(sub("#.*$", "", unix_lines))
unix_lines <- unix_lines[nzchar(unix_lines)]

unix_fields <- strsplit(unix_lines, "[[:space:]]+")
unix_fields <- unix_fields[lengths(unix_fields) > 1L]

unix_map <- bind_rows(lapply(unix_fields, function(x) {
  tibble(
    extension = x[-1L],
    media_type = tolower(x[1L]),
    source = "debian"
  )
}))


# 4. Reconciliation -------------------------------------------------------

extension_assertions <- bind_rows(mime_map, unix_map) |>
  distinct() |>
  arrange(extension, media_type, source)

media_types <- extension_assertions |>
  left_join(
    iana |>
      transmute(
        media_type,
        iana_registered = TRUE,
        iana_reference = Reference
      ) |>
      distinct(),
    by = "media_type"
  ) |>
  mutate(
    iana_registered = coalesce(iana_registered, FALSE)
  )


# 5. Diagnostics ----------------------------------------------------------

# Conflicting extension mappings
conflicts <- extension_assertions |>
  group_by(extension) |>
  filter(n_distinct(media_type) > 1L) |>
  ungroup()

# Media types without matching IANA registrations
unregistered <- media_types |>
  filter(!iana_registered)

# IANA coverage by source
iana_coverage <- iana |>
  mutate(
    in_mime = media_type %in% mime_map$media_type,
    in_debian = media_type %in% unix_map$media_type,
    in_either = in_mime | in_debian
  ) |>
  group_by(category) |>
  summarise(
    registered = n(),
    mime = sum(in_mime),
    debian = sum(in_debian),
    combined = sum(in_either),
    coverage = round(100 * mean(in_either), 1),
    .groups = "drop"
  )

write.csv(iana_coverage, "iana_coverage.csv", row.names = F)

write.csv(conflicts, "conflicts.csv", row.names = F)
write.csv(media_types, "media_types.csv", row.names = F)

# 6. Operational lookup table --------------------------------------------

media_type_lookup <- media_types |>
  mutate(extension = tolower(extension)) |>
  group_by(extension) |>
  summarise(
    candidates = n_distinct(media_type),
    media_type = if (candidates == 1L) {
      first(media_type)
    } else {
      "application/octet-stream"
    },
    .groups = "drop"
  ) |>
  arrange(extension)


stopifnot(
  !anyDuplicated(media_type_lookup$extension),
  !anyNA(media_type_lookup$extension),
  !anyNA(media_type_lookup$media_type),
  all(nzchar(media_type_lookup$extension))
)

table(media_type_lookup$candidates)

media_type_review <- extension_assertions |>
  group_by(extension) |>
  summarise(
    candidates = n_distinct(media_type),
    alternatives = paste(
      sort(unique(media_type)),
      collapse = "; "
    ),
    .groups = "drop"
  ) |>
  filter(candidates > 1L) |>
  mutate(
    preferred = NA_character_,
    rationale = NA_character_
  )

write.csv(media_type_review, "media_type_review.csv", row.names=F)
