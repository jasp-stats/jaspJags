old.coda.samples <- rjags::coda.samples
# The folder of the tests, resolved now: jaspTools::runAnalysisSyntax changes the working directory while the analysis runs
jagsTestDir <- normalizePath(testthat::test_path())
new.coda.samples <- function(...) {
  targetFile <- getOption("JASP_JAGS_UNITTEST_DATAFILE")
  if (is.null(targetFile))
    stop("JASP_JAGS_UNITTEST_DATAFILE is not set!", domain = NA)

  return(readRDS(file.path(jagsTestDir, targetFile)))
}

jaspTools:::replaceFn("coda.samples", new.coda.samples, "rjags")
