test_that(".requireKey gives no key when an installed version fails its spec", {
  ## setupPackages() skips Require() when the key matches one recorded after an earlier call. If
  ## that call could not install (e.g., the package was loaded), the unmet spec must not be recorded.
  lp <- .libPaths()[1]
  have <- as.character(packageVersion("stats"))
  expect_false(is.null(.requireKey(paste0("stats (>= ", have, ")"), character(), FALSE, lp)))
  expect_null(.requireKey("stats (>= 999.0)", character(), FALSE, lp))
  expect_null(.requireKey(c("utils", "stats (>= 999.0)"), character(), FALSE, lp))
  expect_false(is.null(.requireKey("stats", character(), FALSE, lp)))
})
