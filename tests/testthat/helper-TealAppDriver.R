# Setup timeout options for shinytest2 if none are set in options nor on environment variables
# (copied from `teal.modules.general`)
withr::local_options(
  list(
    shinytest2.timeout = getOption(
      "shinytest2.timeout",
      default = Sys.getenv("SHINYTEST2_TIMEOUT", unset = 60 * 1000)
    ),
    shinytest2.load_timeout = getOption(
      "shinytest2.load_timeout",
      default = Sys.getenv("SHINYTEST2_LOAD_TIMEOUT", unset = 120 * 1000)
    ),
    shinytest2.duration = getOption(
      "shinytest2.duration",
      default = Sys.getenv("SHINYTEST2_DURATION", unset = 2 * 1000)
    )
  ),
  .local_envir = testthat::test_env()
)

init_teal_app_driver <- function(...) {
  testthat::with_mocked_bindings(
    {
      TealAppDriver <- getFromNamespace("TealAppDriver", "teal") # nolint: object_name.
      TealAppDriver$new(teal::init(...), teal_options = list(shiny.fullstacktrace = TRUE))
    },
    shinyApp = function(ui, server, ...) {
      functionBody(server) <- bquote({
        # Hint to shinytest2 that this package should be available (via {globals})
        .hint_to_load_package <- tm_g_gh_boxplot # Hint to shinytest2 when looking for packages in globals
        .(functionBody(server))
      })

      shiny::shinyApp(ui, server, ...)
    },
    # The relevant shinyApp call in `TealAppDriver` is being called without prefix,
    # hence why the package bindings that is changed is in {teal} and not {shiny}
    .package = "teal"
  )
}

# Helper that extends `expect_no_shiny_error` by printing logs if shiny errors are found
verbose_expect_no_shiny_error <- function(app_driver) {
  validation_elements <- app_driver$get_html(
    ".shiny-output-error:not(.shiny-output-error-validation)"
  )
  if (length(validation_elements) > 0L) {
    print(format(app_driver$get_logs()))
  }
  testthat::expect_null(validation_elements, info = "Shiny error is observed")
}
