test_that("outside RStudio or Positron only a message is shown", {
  skip_if("tools:positron" %in% search())
  local_mocked_bindings(isAvailable = function(...) FALSE, .package = "rstudioapi")
  expect_message(SR_open_folder_in_pane(getwd()), "No RStudio")
})

test_that("Jupyter path relative to server root", {
  expect_equal(SR_jupyter_rel_path("/home/u/proj/out",
                                   c("/srv", "/home/u", "/home/u/proj")), "out")
  expect_equal(SR_jupyter_rel_path("/home/u", "/home/u/"), "")
  expect_equal(SR_jupyter_rel_path("/data/x", "/"), "data/x")
  expect_true(is.na(SR_jupyter_rel_path("/home/user2", "/home/u")))
  expect_true(grepl("data-commandlinker-args='{\"path\":\"a&#39;b\"}'",
                    SR_jupyter_button("a'b"), fixed = TRUE))
})

test_that("missing folder gives error", {
  expect_error(SR_open_folder_in_pane("does/not/exist"), "Folder does not exist")
  skip_on_os(c("mac", "linux", "solaris"))
  expect_error(SR_open_folder_in_explorer("does/not/exist"), "Folder does not exist")
})

