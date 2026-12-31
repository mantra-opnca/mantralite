# The behaviours in which mantralite may differ from the native package, one test for each entry
# of `lite_behaviours` in tools/check-parity.R.

test_that("a device is refused only by the executable", {
  # An executable that accepts the device is given it, and its answer is the result.
  withr::with_options(list(mantralite.executable = fake_mantra()), {
    result <- mantra_units("kg", solver = mantra_solver(device = "cuda"))
    expect_identical(result$unit, "on cuda")
    expect_identical(attr(result, "argv"), c("--device", "cuda", "units", "kg"))
  })

  # What the device computed is on the result, and none is there without one.
  withr::with_options(list(mantralite.executable = fake_mantra()), {
    device <- attr(result, "device")
    expect_identical(device$items_on_device, 45L)
    expect_identical(device$items_on_host, list(`step limit` = 3L))
    expect_identical(device$start_seconds, 0.3871234)
    expect_output(print(result), "device: cuda (a card), 45 of 48 items; on the host: 3 (step limit)",
      fixed = TRUE)
    host <- suppressWarnings(mantra_units("kg"))
    expect_null(attr(host, "device"))
    expect_no_match(capture.output(print(host)), "device")
  })
  device$items_on_host <- setNames(list(), character())
  expect_identical(mantralite:::device_line(device), "cuda (a card), 45 of 45 items")

  # The installed one: a refusal is its own, word for word.
  skip_without_cli(direct = TRUE)
  skip_if_not("device" %in% vapply(
    jsonlite::fromJSON(processx::run(mantra_cli_info()$path, "commands",
      env = mantralite:::child_environment())$stdout, simplifyVector = FALSE)$global,
    function(arg) arg$id, ""
  ), "the installed executable has no --device")
  # No command that only parses a unit computes on a device, so every build refuses this one.
  direct <- processx::run(mantra_cli_info()$path, c("--device", "cuda", "units", "kg"),
    error_on_status = FALSE, env = mantralite:::child_environment())
  expect_false(direct$status == 0)
  refusal <- expect_error(mantra_units("kg", solver = mantra_solver(device = "cuda")),
    class = "mantra_error")
  expect_match(direct$stderr, conditionMessage(refusal), fixed = TRUE)
})

test_that("the native package still refuses a device, so the difference is still one", {
  skip_on_cran()
  skip_if_not_installed("mantra")
  skip_if_not_installed("callr")
  refusal <- callr::r(function() {
    if (!"device" %in% names(formals(mantra::mantra_solver))) return(NULL)
    root <- Sys.getenv("MANTRA_ROOT", path.expand("~/mantra"))
    model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
    events <- file.path(root, "fixtures", "one_compartment_oral.events.json")
    if (!file.exists(model)) return(NULL)
    tryCatch({
      mantra::mantra_simulate(model, events, solver = mantra::mantra_solver(device = "cuda"))
      "accepted"
    }, error = conditionMessage)
  })
  skip_if(is.null(refusal), "needs a native package with `device`, and MANTRA's fixtures")
  expect_match(refusal, "built without a device back end", fixed = TRUE)
})
