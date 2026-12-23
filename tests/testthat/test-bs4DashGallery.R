test_that("bs4DashGallery works when bs4Dash is attached before shiny", {
  skip_if_not_installed("thematic")
  skip_if_not_installed("waiter")

  before_search <- search()
  on.exit(
    {
      added <- setdiff(search(), before_search)
      for (pkg in added) {
        if (startsWith(pkg, "package:")) {
          detach(pkg, character.only = TRUE, unload = FALSE)
        }
      }
    },
    add = TRUE
  )

  app <- bs4DashGallery()
  expect_s3_class(app, "shiny.appobj")
})
