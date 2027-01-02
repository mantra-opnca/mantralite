# The record table of the book's chapter on data (mantra-book, examples/records/corrected.csv): one
# participant with a missing, an excluded and a censored result.
book_records <- function() {
  utils::read.csv(text = "PT,MIN,TYPE,DOSE,CONC,MISS,BLQ,LIMIT,SEQ,EXCLUDE,WT,CRCL
P01,0,S,,,1,0,,0,,71,94
P01,0,D,100,,1,0,,1,,71,94
P01,30,S,,1960,0,0,,0,,71,94
P01,60,S,,2723,0,0,,0,,71,94
P01,120,S,,2946,0,0,,0,,71,94
P01,240,S,,2289,0,0,,0,,71,94
P01,480,S,,1072,0,0,,0,,71,87
P01,720,S,,532,0,0,,0,damaged tube,71,87
P01,1440,S,,,0,1,100,0,,71,87", colClasses = "character")
}

flag_01 <- function() binding_flag(true = "1", false = "0")

# Its profile, built as the book's script builds binding.json.
book_profile <- function(data = book_records()) {
  mantra_binding(data, profile_id = "oral-records") |>
    binding_columns(id = PT, time = MIN, evid = TYPE, amt = DOSE, dv = CONC, mdv = MISS, cens = BLQ, lloq = LIMIT,
      order = SEQ, exclusion_reason = EXCLUDE) |>
    binding_events(c(S = "observation", D = "dose"), default_route = "extravascular") |>
    binding_flags(mdv = flag_01(), cens = flag_01()) |>
    binding_units(time = binding_unit("min", "h", factor = 1 / 60), amount = "mg",
      concentration = binding_unit("ng/mL", "mg/L", factor = 0.001), rate = "mg/h") |>
    binding_covariate(WT, unit = "kg", missing = "forbidden") |>
    binding_series(CRCL, unit = "mL/min", missing = "forbidden")
}

# Two doses by two routes and two assays of one sample.
mixed_records <- function() {
  data.frame(ID = "001", TIME = c(0, 2, 2, 2), SEQ = c(0, 0, 1, 2), EVID = c(1, 0, 0, 1),
    ROUTE = c("PO", "", "", "IVI"), FORM = c("TAB", "", "", "SOL"), AMT = c(100, NA, NA, 120),
    RATE = c(NA, NA, NA, 60), DUR = NA, DV = c(NA, 1250, NA, NA), DVID = c(NA, 1, 2, NA),
    DVU = c("", "ng/mL", "ug/mL", ""), MDV = c(1, 0, 0, 1), CENS = c(0, 0, 1, 0), LLOQ = c(NA, 5, 0.002, NA))
}

mixed_profile <- function(data = mixed_records()) {
  mantra_binding(data, profile_id = "mixed") |>
    binding_columns(id = ID, time = TIME, evid = EVID, order = SEQ, amt = AMT, rate = RATE, dur = DUR, dv = DV, mdv = MDV,
      cens = CENS, lloq = LLOQ) |>
    binding_events(c("0" = "observation", "1" = "dose")) |>
    binding_flags(mdv = flag_01(), cens = flag_01()) |>
    binding_units(time = "h", amount = "mg", concentration = "mg/L", rate = "mg/h") |>
    binding_route(ROUTE, codes = c(PO = "extravascular", B = "bolus", IVI = "infusion")) |>
    binding_dose_tag(FORM, levels = c(TAB = "tablet", SOL = "solution"), missing = "forbidden") |>
    binding_endpoint(DVID, codes = c("1" = "PARENT", "2" = "METABOLITE")) |>
    binding_observation_units(DVU, conversions = list("ng/mL" = binding_unit("ng/mL", "mg/L", factor = 0.001),
      "ug/mL" = binding_unit("ug/mL", "mg/L", factor = 1)))
}

profile_of <- function(binding) jsonlite::fromJSON(as.character(binding), simplifyVector = FALSE)
# JSON without the order of the fields of its objects.
unordered <- function(x) {
  if (!is.list(x)) return(x)
  x <- lapply(x, unordered)
  if (is.null(names(x))) x else x[order(names(x))]
}

run_copied <- function(code, data) eval(parse(text = code), list2env(list(d = data), parent = asNamespace("mantralite")))
