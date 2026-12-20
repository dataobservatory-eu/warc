devtools::load_all()

root <- "D:/_packages/warcexample/data-raw/delini-v010"

fixture <- file.path(root, "dēliņi-collection-v010.wacz")

observation <- observe_wacz(fixture)

# Observe the package and its constituent inventory.

observation$file
observation$bytes
observation$inventory

# Inspect the original metadata declarations.

str(observation$datapackage)
str(observation$datapackage_digest)

# Inspect the declared resources separately.

observation$datapackage$resources

# Compare with the previously established reference observations.

stopifnot(
  observation$bytes == 1180856,
  nrow(observation$inventory) == 5L,
  observation$datapackage$wacz_version == "1.1.1",
  observation$datapackage$title == "Dēliņi Collection v0.1.0",
  nrow(observation$datapackage$resources) == 3L
)
