library(dplyr)

mime_map <- data.frame(
  extension = names(mime::mimemap),
  media_type = unname(mime::mimemap),
  source = "mime",
  stringsAsFactors = FALSE
)

write.csv(
  mime_map,
  here::here("data-raw", "media_types", "mime.csv"),
  row.names = FALSE
)

packageVersion("mime")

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

mime_map <- read.csv(
  here::here("data-raw", "media_types", "mime.csv"),
  stringsAsFactors = FALSE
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
  mutate(
    extension = tolower(extension),
    media_type = tolower(media_type)
  ) |>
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


# 5. Curated reconciliation -----------------------------------------------

extension_assertions <- extension_assertions |>
  mutate(extension = tolower(extension)) |>
  distinct()

curated <- read.csv(
  here::here(
    "data-raw", "media_types",
    "media_type_review_curated.csv"
  ),
  stringsAsFactors = FALSE
)

curated <- curated |>
  mutate(
    extension = tolower(extension),
    preferred = tolower(preferred)
  )

stopifnot(
  !anyDuplicated(curated$extension),
  !anyNA(curated$preferred),
  all(nzchar(curated$preferred)),
  !anyNA(curated$rationale),
  all(nzchar(curated$rationale))
)

media_type_lookup <- extension_assertions |>
  group_by(extension) |>
  summarise(
    candidates = n_distinct(media_type),
    media_type = first(media_type),
    .groups = "drop"
  ) |>
  left_join(
    select(curated, extension, preferred, rationale),
    by = "extension"
  ) |>
  mutate(
    media_type = case_when(
      !is.na(preferred) ~ preferred,
      candidates == 1L ~ media_type,
      TRUE ~ NA_character_
    ),
    iana_registered = media_type %in% iana$media_type
  ) |>
  select(-preferred)

mapping_sources <- extension_assertions |>
  group_by(extension, media_type) |>
  summarise(
    source = paste(sort(unique(source)), collapse = "; "),
    .groups = "drop"
  )

media_type_lookup <- media_type_lookup |>
  left_join(
    mapping_sources,
    by = c("extension", "media_type")
  ) |>
  mutate(
    source = coalesce(source, "curation")
  ) |>
  select(
    extension, media_type, candidates,
    iana_registered, source, rationale
  ) |>
  arrange(extension)

stopifnot(
  !anyDuplicated(media_type_lookup$extension),
  !anyNA(media_type_lookup$media_type)
)

# 6. Public package data --------------------------------------------------

media_type_lookup <- as.data.frame(media_type_lookup)

usethis::use_data(
  media_type_lookup,
  internal = FALSE,
  overwrite = TRUE
)

