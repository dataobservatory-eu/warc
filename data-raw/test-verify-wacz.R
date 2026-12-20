devtools::load_all()

root <- "D:/_packages/warcexample/data-raw/delini-v010"

fixture <- file.path(root, "dēliņi-collection-v010.wacz")

verification <- verify_wacz(fixture)

# Inspect independently computed resource-level evidence.

print(verification$resources)

# Inspect manifest fixity and signature-related declarations.

verification$manifest
verification$signed_hash_consistent
verification$signature_verified
verification$valid

# Confirm the previously established reference results.

stopifnot(
  isTRUE(verification$valid),
  isTRUE(verification$resources_valid),
  isTRUE(verification$manifest$valid),
  isTRUE(verification$signed_hash_consistent),
  is.na(verification$signature_verified)
)
