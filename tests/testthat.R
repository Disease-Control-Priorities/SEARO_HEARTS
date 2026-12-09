# Run from the app folder:  Rscript tests/testthat.R
# Needs a published bundle (data/ and model/ from uw-who-seahearts/scripts/app_artifacts.R --publish).
testthat::test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
