devtools::load_all()

root <- "D:/_packages/warcexample/data-raw/delini-v010"

fixture <- file.path(root, "dēliņi-collection-v010.wacz")

destination <- extract_wacz(fixture)

warc_file <- file.path(destination, "archive", "data.warc.gz")

observation <- observe_warc(warc_file)

# Inspect the physical archive and its documentary constituents.

observation$bytes
observation$compressed
length(observation$records)

# Inspect the first record without interpreting its content block.

observation$records[[1]]

# Summarise the observed WARC versions and record types.

versions <- vapply(
  observation$records,
  function(record) record$version,
  character(1)
)

types <- vapply(
  observation$records,
  function(record) record$headers[["WARC-Type"]],
  character(1)
)

print(table(versions))
print(table(types))

# Preserve the original WARC record identifiers for inspection.

record_ids <- vapply(
  observation$records,
  function(record) record$headers[["WARC-Record-ID"]],
  character(1)
)

head(record_ids)
anyDuplicated(record_ids)
