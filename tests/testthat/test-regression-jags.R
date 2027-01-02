test_that("invalid custom inference tabs use a whole translated diagnostic and retain tab positions (PR234)", {
  original <- getFromNamespace(".JAGScustomInference", "jaspJags")
  scope <- new.env(parent = environment(original))
  scope$createJaspHtml <- function(text, position) list(text = text, position = position)
  scope$gettextf <- function(message, ...) {
    if (identical(message, 'options[["customInference"]][[%d]] is invalid!'))
      sprintf("TRANSLATED invalid tab %d", ...)
    else gettextf(message, ...)
  }
  custom <- original
  environment(custom) <- scope
  # Plain R collectors, never native jaspResults objects.
  result <- new.env(parent = emptyenv())
  result$mainContainer <- new.env(parent = emptyenv())
  options <- list(customInference = list(list(parameter = "mu"), list(parameter = "theta")))
  custom(result, options, NULL)
  expect_setequal(ls(result$mainContainer), c("customInferencemu", "customInferencetheta"))
  for (i in seq_along(options$customInference)) {
    value <- result$mainContainer[[paste0("customInference", options$customInference[[i]]$parameter)]]
    expect_identical(value$text, sprintf("TRANSLATED invalid tab %d", i))
    expect_identical(value$position, i + 1L)
  }
})

test_that("stacked density axis translates while density data and numerical scales are preserved (PR234)", {
  original <- getFromNamespace(".JAGSstackedDensityPlot", "jaspJags")
  compute <- getFromNamespace(".JAGScomputeStackedDensityPlotData", "jaspJags")
  params <- c("theta[1]", "theta[2]")
  samples <- array(rep(stats::qnorm(stats::ppoints(128)), 4), dim = c(128, 2, 2),
                   dimnames = list(NULL, params, NULL))
  object <- compute(params, list(samples = samples))
  render <- function(translated) {
    scope <- new.env(parent = environment(original))
    scope$gettext <- function(message, ...) {
      if (translated && identical(message, "Density")) "TRANSLATED_DENSITY"
      else gettext(message, ...)
    }
    scope$createJaspPlot <- function(plot, ...) {
      out <- new.env(parent = emptyenv())
      out$plot <- plot
      out$dependOn <- function(...) NULL
      out
    }
    draw <- original
    environment(draw) <- scope
    container <- new.env(parent = emptyenv())
    container$statePlotRibbonData <- list()
    draw(container, NULL, list(parameter = "theta"), object, params, 1L)
    container$theta$plot
  }
  english <- render(FALSE)
  translated <- render(TRUE)
  expect_identical(english$scales$get_scales("y")$name, "Density")
  expect_identical(translated$scales$get_scales("y")$name, "TRANSLATED_DENSITY")
  expect_identical(translated$data, object$plotData)
  expect_identical(translated$data, english$data)
  expect_identical(translated$scales$get_scales("x")$breaks, english$scales$get_scales("x")$breaks)
  expect_identical(translated$scales$get_scales("x")$limits, english$scales$get_scales("x")$limits)
  expect_identical(translated$scales$get_scales("y")$breaks, english$scales$get_scales("y")$breaks)
  expect_identical(translated$scales$get_scales("y")$limits, english$scales$get_scales("y")$limits)
})
