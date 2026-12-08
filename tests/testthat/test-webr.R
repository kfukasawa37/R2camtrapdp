## Features that need Python or V8 must not crash under webR.
test_that("under webR, Python / V8 features are skipped or fail clearly", {
  local_mocked_bindings(.ctdp_is_webr = function() TRUE)
  expect_error(ctdp_validate_frictionless(tempdir()), "not available under webR")
  dp <- R6_CamtrapDP$new()
  expect_error(dp$validate_frictionless(), "not available under webR")
  dp$resources <- list(list(name = "x", path = "x.csv"))
  dp$profile <- "https://example.org/profile.json"
  iss <- dp$check_descriptor(check_schemas = FALSE, jsonschema = "{}", summarize = FALSE)
  expect_true(any(iss$constraint == "jsonschema" & iss$severity == "warning" &
                    grepl("not available under webR", iss$message)))
})
