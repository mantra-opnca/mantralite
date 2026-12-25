# How the models of a project are related, as the page draws them. MANTRA records a revision for
# every set of bytes and origin: importing five runs of one model records five revisions, and
# keeping a fit's estimates records a revision that holds them. The page shows a model once, with
# what is known to be the same model (identical bytes, never a likeness), and says of every link
# which of these it is:
#
#   structure   the model was changed, or composed from others
#   start       only declared values changed (`set_initial`, `set_covariance`)
#   estimates   a fit's estimates were written into the model
#
# A run is linked to the run whose result it read, by the digest both record.

app_value_operations <- c("set_initial", "set_covariance")

# An operation in a few words. Every kind names its subject under one of a few fields; a kind
# not known here still reads as its own name and subject.
app_operation_text <- function(operation) {
  kind <- or_default(operation$kind, "edit")
  short <- function(value) if (is.numeric(value)) format(signif(value, 4), trim = TRUE) else as.character(value)
  id_of <- function(value) if (is.list(value)) value$id else value
  switch(kind,
    set_initial = sprintf("%s = %s", operation$parameter, short(operation$value)),
    set_covariance = if (identical(operation$row, operation$column)) {
      sprintf("omega(%s) = %s", operation$row, short(operation$value))
    } else {
      sprintf("omega(%s, %s) = %s", operation$row, operation$column, short(operation$value))
    },
    add_covariate_effect = ,
    add_covariate_term = sprintf("%s on %s", operation$covariate, operation$individual_parameter),
    add_peripheral = "peripheral compartment added",
    set_residual_error = sprintf("residual error of %s", operation$endpoint),
    json_patch = "edited as a JSON patch",
    {
      subject <- NULL
      for (field in c("id", "effect", "individual", "covariate", "block", "endpoint", "reaction", "field", "rule",
        "register", "assignment", "chain", "slot", "to")) {
        value <- id_of(operation[[field]])
        if (is.character(value) && length(value) == 1L) {
          subject <- value
          break
        }
      }
      trimws(paste(gsub("_", " ", kind), or_default(subject, "")))
    }
  )
}

app_link_kind <- function(derivation) {
  if (identical(derivation$kind, "initialized_from")) return("estimates")
  kinds <- vapply(derivation$operations, function(operation) or_default(operation$kind, ""), "")
  if (length(kinds) && all(kinds %in% app_value_operations)) "start" else "structure"
}

# The run whose result each run read: the digest of what an analysis was given is the digest of
# an artifact another run wrote. A run keeps copies of what it read, so the writer is the run of
# a command that computes that kind of result. No writer in the project, no link.
app_run_reads <- function(listing) {
  writers <- list(
    fit_estimates = c("fit", "fit-pipeline"),
    parameter_uncertainty_report = c("uncertainty", "sir", "fit", "fit-pipeline")
  )
  roles <- c(parameter_uncertainty_report = "parameter_uncertainty_report", fit = "fit_estimates", fit_result = "fit_estimates")
  analyses <- stats::setNames(listing$analyses, app_ids(listing$analyses, "analysis_id"))
  analysis_of <- lapply(stats::setNames(listing$attempts, app_ids(listing$attempts, "attempt_id")),
    function(attempt) analyses[[attempt$analysis_id]])
  held <- list()
  for (run in listing$runs) {
    for (artifact in run$artifacts) {
      if (!or_default(artifact$kind, "") %in% names(writers) || is.null(artifact$digest$hex)) next
      held[[length(held) + 1L]] <- list(attempt = run$attempt_id, command = or_default(analysis_of[[run$attempt_id]]$command, run$command), kind = artifact$kind,
        hex = artifact$digest$hex, at = or_default(run$created_at, ""))
    }
  }
  writer <- function(kind, hex, self) {
    found <- Filter(function(entry) {
      identical(entry$kind, kind) && identical(entry$hex, hex) && !identical(entry$attempt, self) &&
        entry$command %in% writers[[kind]]
    }, held)
    if (!length(found)) return(NULL)
    rank <- vapply(found, function(entry) match(entry$command, writers[[kind]]), 1L)
    found[[order(rank, vapply(found, function(entry) entry$at, ""))[1]]]$attempt
  }
  reads <- list()
  for (attempt in names(analysis_of)) {
    requests <- analysis_of[[attempt]]$requests
    for (role in intersect(names(roles), names(requests))) {
      from <- writer(roles[[role]], or_default(requests[[role]]$digest$hex, ""), attempt)
      if (is.null(from)) next
      reads[[attempt]] <- list(attempt = from, what = roles[[role]])
      break
    }
  }
  # An imported run states no request by role. One that holds a fit's estimates and is not a fit
  # was given them.
  for (entry in held) {
    if (!is.null(reads[[entry$attempt]]) || !identical(entry$kind, "fit_estimates") ||
      entry$command %in% writers$fit_estimates) next
    from <- writer(entry$kind, entry$hex, entry$attempt)
    if (!is.null(from)) reads[[entry$attempt]] <- list(attempt = from, what = entry$kind)
  }
  reads
}

# The values a revision carries from a fit, as its transfer records them.
app_carried <- function(derivation) {
  if (!identical(derivation$kind, "initialized_from")) return(NULL)
  transfer <- derivation$transfer
  list(
    attempt = derivation$attempt, base = derivation$base,
    parameters = unname(Map(function(id, value) list(id = id, value = value),
      names(transfer$parameters), transfer$parameters)),
    kept_declared = as.list(unlist(transfer$kept_declared)),
    converged = transfer$source_status$converged
  )
}

# The project's models: one entry for the revisions that are the same bytes, with the link to
# the model it came from. Every link is listed; the first that closes no circle is the parent a
# tree shows it under.
app_models <- function(listing, runs, names_of) {
  revisions <- listing$revisions
  if (!length(revisions)) return(list(models = list(), links = list()))
  ids <- app_ids(revisions, "revision_id")
  digest <- vapply(revisions, function(revision) {
    or_default(revision$model$digest$hex, revision$revision_id)
  }, "")
  recorded <- vapply(revisions, function(revision) or_default(revision$recorded_at, ""), "")
  # A model's runs in the order they were made.
  made <- vapply(listing$runs, function(run) or_default(run$created_at, ""), "")
  names(made) <- app_ids(listing$runs, "attempt_id")
  when <- unname(made[vapply(runs, function(run) or_default(run$attempt_id, ""), "")])
  runs <- runs[order(is.na(when), when)]
  run_revision <- vapply(runs, function(run) or_default(run$revision_id, ""), "")
  run_attempt <- vapply(runs, function(run) or_default(run$attempt_id, ""), "")

  members <- unname(split(seq_along(revisions), factor(digest, unique(digest))))
  named <- vapply(ids, function(id) length(names_of[[id]]) > 0L, logical(1))
  native <- vapply(revisions, function(revision) !identical(revision$derivation$kind, "imported_from"), logical(1))
  # The revision a model is addressed by: a named one, then one with an origin, then the first.
  members <- members[order(vapply(members, function(at) min(recorded[at]), ""))]
  members <- lapply(members, function(at) at[order(!named[at], !native[at], recorded[at], ids[at])])
  lead <- vapply(members, function(at) ids[at[1]], "")
  model_of <- stats::setNames(rep(lead, lengths(members)), ids[unlist(members)])

  links <- list()
  for (group in seq_along(members)) {
    for (at in members[[group]]) {
      revision <- revisions[[at]]
      derivation <- revision$derivation
      if (derivation$kind %in% c("created", "imported_from", "inspired_by")) next
      for (source in app_derivation_sources(derivation)) {
        from <- unname(model_of[source$source])
        if (is.na(from) || identical(from, lead[[group]])) next
        links[[length(links) + 1L]] <- list(
          from = from, to = lead[[group]], kind = app_link_kind(derivation),
          relation = derivation$kind, capture = revision$capture, revision = revision$revision_id,
          changes = as.list(vapply(derivation$operations, app_operation_text, "")),
          note = revision$note, attempt = derivation$attempt, recorded_at = revision$recorded_at
        )
      }
    }
  }
  strength <- vapply(links, function(link) match(or_default(link$capture, ""), c("recorded", "asserted"), 3L), 1L)
  links <- links[order(strength, vapply(links, function(link) or_default(link$recorded_at, ""), ""))]
  created <- vapply(members, function(at) {
    any(vapply(revisions[at], function(revision) identical(revision$derivation$kind, "created"), logical(1)))
  }, logical(1))
  parent <- list()
  primary <- list()
  for (link in links) {
    if (!is.null(parent[[link$to]]) || link$to %in% lead[created]) next
    above <- link$from
    while (!is.null(above) && !identical(above, link$to)) above <- parent[[above]]
    if (identical(above, link$to)) next
    parent[[link$to]] <- link$from
    primary[[link$to]] <- link
  }

  models <- lapply(seq_along(members), function(group) {
    at <- members[[group]]
    own <- revisions[at]
    first <- own[[1]]
    mine <- runs[run_revision %in% ids[at]]
    names <- unique(unlist(lapply(ids[at], function(id) names_of[[id]])))
    run_names <- function(command) {
      unlist(lapply(mine, function(run) if (is.null(command) || identical(run$command, command)) run$names))
    }
    link <- primary[[lead[[group]]]]
    carrier <- Filter(function(revision) identical(revision$derivation$kind, "initialized_from"), own)
    list(
      id = lead[[group]], short_id = app_short(lead[[group]]),
      label = or_default(c(names, run_names("fit"), run_names(NULL))[1], app_short(lead[[group]])),
      names = as.list(names), model_id = first$model$model_id, semantic_hash = first$model$semantic_hash,
      revisions = as.list(ids[at]), parent = parent[[lead[[group]]]],
      parents = as.list(unique(vapply(Filter(function(link) identical(link$to, lead[[group]]), links),
        function(link) link$from, ""))),
      link = link,
      origin = if (!is.null(link)) link$relation else if (created[[group]]) "created" else first$derivation$kind,
      imported = !created[[group]] && is.null(link) && !any(native[at]),
      capture = if (is.null(link)) first$capture else link$capture,
      note = or_default(link$note, first$note), recorded_at = first$recorded_at,
      carried = if (length(carrier)) app_carried(carrier[[1]]$derivation),
      runs = as.list(run_attempt[run_revision %in% ids[at]]),
      selected = any(vapply(mine, function(run) length(run$selected_by) > 0L, logical(1)))
    )
  })
  list(models = models, links = unname(links))
}

# The revisions that are the same model as this one.
app_same_model <- function(workspace, project, revision) {
  listing <- app_listing(workspace, project)
  hex <- app_revision_entry(workspace, project, revision)$model$digest$hex
  app_ids(Filter(function(entry) identical(entry$model$digest$hex, hex), listing$revisions), "revision_id")
}
