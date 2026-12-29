# Builds the demonstration project of the mantralite articles: the project the application's
# walkthrough shows. It takes under a minute and needs the MANTRA executable.
#
#   source(system.file("extdata", "study", "build-project.R", package = "mantralite"))
#   project <- build_study("oral-study")     # a new directory
#   mantra_app(dirname(project))
#
# Every step is an exported mantralite function, so it can also be read as an example.

build_study <- function(path = file.path(tempdir(), "mantra-study", "oral-study"),
                        study = system.file("extdata", "study", package = "mantralite")) {
  if (file.exists(path)) stop("`", path, "` already exists; give a new directory", call. = FALSE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  work <- tempfile("study-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  file <- function(name) file.path(work, name)
  given <- function(name) file.path(study, name)

  # Submits a step, waits for it, and gives the attempt it became.
  run <- function(name, revision, view, command, args = NULL, requests = NULL) {
    mantralite::mantra_project_new_step(name, args = args, project = path, revision = revision,
      view = view, command = command, requests = requests)
    done <- mantralite::mantra_project_submit(file.path(path, "steps", name), wait = TRUE)
    done$attempt_id
  }

  # 1. The project, and the trial's CSV bound to MANTRA's event document.
  mantralite::mantra_project_init(path, name = "Oral study")
  mantralite::mantra_bind_data(given("study.csv"), binding = given("binding.json"),
    output = file("events.json"), report_output = file("binding-report.json"))
  mantralite::mantra_project_add_data(file("events.json"), path, source = given("study.csv"),
    binding = given("binding.json"), report = file("binding-report.json"), name = "trial")

  # 2. One compartment. The first fit stops at the default 30 iterations, before it converges.
  mantralite::mantra_project_add_model(given("base.model.json"), path, name = "one-compartment")
  run("one-short", "one-compartment", "trial", "fit", c("--threads", "2"))
  longer <- c("--max-iterations", "200", "--threads", "2")
  one <- run("one-fit", "one-compartment", "trial", "fit", longer)

  # 3. A second compartment, then body weight on clearance.
  mantralite::mantra_project_transform("one-compartment", path, name = "two-compartment",
    operations = as_json(list(kind = "add_peripheral",
      clearance = list(id = "Q", value = 2, unit = "L/h", domain = "positive"),
      volume = list(id = "VP", value = 30, unit = "L", domain = "positive"))),
    note = "The last samples fall slower than one compartment allows")
  two <- run("two-fit", "two-compartment", "trial", "fit", longer)
  mantralite::mantra_project_transform("two-compartment", path, name = "weight-on-clearance",
    operations = as_json(list(kind = "add_covariate_effect", individual_parameter = "CL_i",
      covariate = "WT", form = "power", reference = 70,
      coefficient = list(id = "WT_CL", value = 0.5, unit = "1", domain = "real"))),
    note = "Clearance rises with body weight")
  weight <- run("weight-fit", "weight-on-clearance", "trial", "fit", longer)

  # 4. The three fits compared, and one chosen.
  mantralite::mantra_project_compare(one, c(two, weight), path, name = "structural-models",
    note = "One compartment, two compartments, and weight on clearance")
  mantralite::mantra_project_decide(path, comparison = "structural-models", select = weight,
    rationale = "The second compartment describes the late samples, and weight explains part of the variability in clearance",
    criteria = "lowest objective among converged fits of the same data", name = "final-model")

  # 5. The chosen fit's estimates: read by an uncertainty run with draws, by a simulation of the
  # trial's own design, and kept as a model.
  mantralite::mantra_project_artifact(weight, path, kind = "fit_estimates", output = file("estimates.json"))
  run("weight-uncertainty", "weight-on-clearance", "trial", "uncertainty",
    c("--draws", "500"), requests = paste0("fit_result=", file("estimates.json")))
  mantralite::mantra_project_transfer(path, from_attempt = weight, to = "weight-on-clearance",
    name = "final", note = "The model at its final estimates")
  simulation <- run("final-simulation", "weight-on-clearance", "trial", "simulate",
    c("--replicates", "200", "--seed", "11", "--threads", "2"), requests = paste0("fit=", file("estimates.json")))

  # 6. Figures of the chosen fit, drawn from a recorded plotset.
  mantralite::mantra_project_starter_plotset(path, fit = weight, simulation = simulation,
    vpc_request = given("vpc.request.json"), output = file("plotset.json"))
  # The forest has a panel for each of the 14 parameters, so it needs a larger page.
  plotset <- jsonlite::fromJSON(file("plotset.json"), simplifyVector = FALSE)
  plotset$plots <- lapply(plotset$plots, function(plot) {
    if (identical(plot$name, "forest")) plot$size <- list(width = 1200, height = 900, dpi = 192)
    plot
  })
  mantralite::mantra_project_add_plotset(plotset, path, name = "review")
  mantralite::mantra_project_render_plotset("review", path)

  # 7. A virtual population on five daily doses.
  mantralite::mantra_generate_events(given("population.request.json"),
    model = extract(path, "final", file("final.model.json")),
    output = file("population.json"), report_output = file("population-report.json"))
  mantralite::mantra_project_add_data(file("population.json"), path,
    request = given("population.request.json"), report = file("population-report.json"),
    name = "once-daily")
  run("daily-simulation", "final", "once-daily", "simulate",
    c("--replicates", "1", "--seed", "12", "--threads", "2"))
  invisible(normalizePath(path))
}

# An operation as the JSON a command reads.
as_json <- function(operation) as.character(jsonlite::toJSON(operation, auto_unbox = TRUE, digits = NA))

# Writes a revision's model to a file and gives the file.
extract <- function(project, revision, output) {
  mantralite::mantra_project_extract(project = project, revision = revision, model_file = output)
  output
}
