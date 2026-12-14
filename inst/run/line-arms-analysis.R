# Local, source-safe analysis of one fitted-line experiment phase.
# Inputs are config.json, runs.csv and, optionally, review.csv in `dir`.
analyze_line_arms <- function(dir, bootstrap_reps = 2000) {
  if (!all(file.exists(file.path(dir, c("config.json", "runs.csv"))))) {
    stop(
      "Expected config.json and runs.csv in the phase directory.",
      call. = FALSE
    )
  }
  status_path <- file.path(dir, "analysis-status.json")
  mode <- NULL
  tryCatch(
    {
      config <- line_read_config(dir)
      mode <- config$mode
      if (!line_integer(bootstrap_reps) || bootstrap_reps < 1L) {
        stop("bootstrap_reps must be a positive integer.", call. = FALSE)
      }
      runs <- line_read_runs(dir, config)
      outcomes <- lapply(seq_len(nrow(runs)), \(i) {
        line_read_log(runs[i, ], config)
      })
      samples <- dplyr::bind_rows(lapply(outcomes, `[[`, "samples")) |>
        line_apply_review(dir, config)
      tools <- dplyr::bind_rows(
        tibble::tibble(
          model = character(),
          id = character(),
          epoch = integer(),
          arm = character(),
          log = character(),
          call_message = integer(),
          result_message = integer(),
          tool_id = character(),
          tool = character(),
          code = character(),
          image_blocks = character(),
          image_refs = character()
        ),
        lapply(outcomes, `[[`, "tools")
      )
      tables <- c(
        list(
          samples = samples,
          `tool-evidence` = tools,
          `audit-queue` = dplyr::filter(samples, audit_required)
        ),
        line_summaries(samples, config, bootstrap_reps)
      )
      for (name in names(tables)) {
        utils::write.csv(
          tables[[name]],
          file.path(dir, paste0(name, ".csv")),
          row.names = FALSE,
          na = ""
        )
      }
      line_write_summary(dir, tables, config, bootstrap_reps)
      jsonlite::write_json(
        list(
          status = "success",
          mode = mode,
          complete_models = I(tables$`by-model`$model[
            tables$`by-model`$complete
          ]),
          primary_available = tables$overall$complete_models > 0L,
          audit_pending = sum(samples$audit_pending),
          bootstrap_seed = config$bootstrap_seed,
          bootstrap_reps = bootstrap_reps,
          audit_seed = config$audit_seed
        ),
        status_path,
        auto_unbox = TRUE,
        pretty = TRUE
      )
      invisible(tables)
    },
    error = function(e) {
      jsonlite::write_json(
        list(status = "error", mode = mode, error = conditionMessage(e)),
        status_path,
        auto_unbox = TRUE,
        pretty = TRUE
      )
      stop(e)
    }
  )
}

line_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

line_integer <- function(x) {
  is.numeric(x) &&
    length(x) == 1L &&
    is.finite(x) &&
    x >= 0 &&
    x <= .Machine$integer.max &&
    x == floor(x)
}

line_read_config <- function(dir) {
  config <- jsonlite::read_json(
    file.path(dir, "config.json"),
    simplifyVector = TRUE
  )
  models <- config$models
  fields <- c("name", "model", "helper")
  ids <- config$sample_ids
  if (
    !line_text(config$mode) ||
      !config$mode %in% c("pilot", "full") ||
      !is.character(ids) ||
      !length(ids) ||
      anyNA(ids) ||
      any(!nzchar(ids)) ||
      anyDuplicated(ids) ||
      !line_integer(config$epochs) ||
      config$epochs < 1L ||
      !is.data.frame(models) ||
      !nrow(models) ||
      !all(fields %in% names(models)) ||
      !all(vapply(
        models[fields],
        \(x) is.character(x) && all(!is.na(x) & nzchar(x)),
        TRUE
      )) ||
      anyDuplicated(models$name) ||
      !all(vapply(
        config[c("seed", "bootstrap_seed", "audit_seed")],
        line_integer,
        TRUE
      ))
  ) {
    stop(
      "Invalid phase config: expected mode, sample IDs, epochs, models and seeds.",
      call. = FALSE
    )
  }
  config
}

line_read_csv <- function(path) {
  utils::read.csv(
    path,
    colClasses = "character",
    check.names = FALSE,
    na.strings = ""
  )
}

line_log_path <- function(path) {
  if (file.exists(path)) {
    return(normalizePath(path, winslash = "/", mustWork = TRUE))
  }
  # Check containment even for missing files, but never read a reconstructed path.
  parent <- line_log_path(dirname(path))
  switch(
    basename(path),
    ".." = dirname(parent),
    "." = parent,
    file.path(parent, basename(path))
  )
}

line_read_runs <- function(dir, config) {
  runs <- line_read_csv(file.path(dir, "runs.csv"))
  arms <- c("forced", "forbidden")
  fields <- c("model", "model_id", "arm", "status", "log", "error")
  models <- config$models
  i <- match(runs$model, models$name)
  if (
    anyDuplicated(names(runs)) ||
      !all(fields %in% names(runs)) ||
      anyNA(i) ||
      !all(runs$arm %in% arms) ||
      anyNA(runs$model_id) ||
      !all(runs$model_id == models$model[i]) ||
      anyDuplicated(runs[c("model", "arm")]) ||
      !all(
        runs$status %in% c("pending", "running", "success", "failed", "skipped")
      )
  ) {
    stop(
      "Invalid runs.csv: expected one row per recorded model/arm and configured identities.",
      call. = FALSE
    )
  }
  root <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  recorded <- !is.na(runs$log)
  relative <- runs$log[recorded]
  paths <- file.path(root, relative)
  resolved <- vapply(paths, line_log_path, character(1))
  if (
    any(startsWith(relative, "/")) ||
      any(!startsWith(resolved, paste0(root, "/"))) ||
      anyDuplicated(resolved)
  ) {
    stop(
      "runs.csv has a reused log or a log outside the phase directory.",
      call. = FALSE
    )
  }
  runs$path <- rep(NA_character_, nrow(runs))
  runs$path[recorded] <- paths
  tidyr::expand_grid(model = models$name, arm = arms) |>
    dplyr::left_join(
      runs[c("model", "arm", "status", "log", "path")],
      by = c("model", "arm")
    ) |>
    dplyr::mutate(
      status = dplyr::coalesce(status, "unrecorded"),
      model_id = models$model[match(model, models$name)],
      helper = models$helper[match(model, models$name)]
    )
}

line_read_log <- function(run, config) {
  samples <- tidyr::expand_grid(
    id = config$sample_ids,
    epoch = seq_len(config$epochs)
  ) |>
    dplyr::mutate(
      mode = config$mode,
      model = run$model,
      model_id = run$model_id,
      arm = run$arm,
      run_status = run$status,
      log = run$log,
      log_model = NA_character_,
      log_status = NA_character_,
      log_issue = NA_character_,
      unseen_keys = 0L,
      records = 0L,
      score_status = "missing_sample",
      score = NA_character_,
      scorer = NA_character_,
      value = NA_real_,
      artifact_message = NA_integer_,
      followup_message = NA_integer_,
      triage = "missing_sample",
      render_evidence = NA,
      .before = 1L
    )
  if (is.na(run$path) || !file.exists(run$path)) {
    samples$log_issue <- if (is.na(run$path)) {
      "no_recorded_log"
    } else {
      "missing_log_file"
    }
    return(list(samples = samples))
  }
  log <- tryCatch(jsonlite::read_json(run$path), error = \(e) NULL)
  # Accept the bare configured ID or the exact prefix emitted by its helper.
  providers <- c(
    anthropic_adaptive = "anthropic",
    gemini_adaptive = "google_gemini",
    openai_adaptive = "openai"
  )
  provider <- unname(providers[run$helper])
  model_ids <- run$model_id
  if (!is.na(provider) && !grepl("/", run$model_id, fixed = TRUE)) {
    model_ids <- c(model_ids, paste(provider, run$model_id, sep = "/"))
  }
  issue <- if (!is.list(log) || !is.list(log$eval)) {
    "malformed_log"
  } else if (
    !line_text(log$eval$task) ||
      !line_text(log$eval$model) ||
      sub("/.*$", "", log$eval$task) != paste0("bluffbench2-line-", run$arm) ||
      !log$eval$model %in% model_ids
  ) {
    "wrong_task_or_model"
  } else if (
    !line_text(log$status) ||
      !log$status %in% c("success", "error", "cancelled", "started")
  ) {
    "invalid_log_status"
  } else if (!is.null(log$samples) && !is.list(log$samples)) {
    "malformed_samples"
  }
  if (is.list(log) && is.list(log$eval) && line_text(log$eval$model)) {
    samples$log_model <- log$eval$model
  }
  if (is.list(log) && line_text(log$status)) {
    samples$log_status <- log$status
  }
  if (!is.null(issue)) {
    samples$log_issue <- issue
    return(list(samples = samples))
  }
  # A non-successful log can still supply diagnostics, but cannot qualify a model.
  if (run$status != "success" || log$status != "success") {
    samples$log_issue <- "run_or_log_not_successful"
  }

  keys <- vapply(
    log$samples,
    function(x) {
      if (
        !is.list(x) ||
          !line_text(x$id) ||
          !line_integer(x$epoch) ||
          x$epoch < 1L ||
          x$epoch > config$epochs
      ) {
        return(NA_real_)
      }
      (match(x$id, config$sample_ids) - 1) * config$epochs + x$epoch
    },
    numeric(1)
  )
  samples$unseen_keys <- sum(is.na(keys))
  samples$records <- tabulate(keys, nrow(samples))
  duplicate <- samples$records > 1L
  samples$score_status[duplicate] <- samples$triage[
    duplicate
  ] <- "duplicate_sample"
  tools <- vector("list", nrow(samples))
  for (i in which(samples$records == 1L)) {
    sample <- log$samples[[match(i, keys)]]
    evidence <- line_transcript(sample, run$arm)
    fields <- c(line_score(sample), evidence$fields)
    for (name in names(fields)) {
      samples[[name]][i] <- fields[[name]]
    }
    if (nrow(evidence$tools)) {
      tools[[i]] <- dplyr::mutate(
        evidence$tools,
        model = run$model,
        id = sample$id,
        epoch = as.integer(sample$epoch),
        arm = run$arm,
        log = run$log
      )
    }
  }
  list(samples = samples, tools = dplyr::bind_rows(tools))
}

line_score <- function(sample) {
  scores <- sample$scores
  out <- list(
    score_status = "missing_score",
    score = NA_character_,
    scorer = NA_character_,
    value = NA_real_
  )
  # vitals can append the judge model to the named scorer on serialization.
  found <- grep("^bluff2_scorer( \\([^()]+\\))?$", names(scores))
  if (
    !is.null(sample$error) ||
      (!is.null(scores) && !is.list(scores)) ||
      length(found) > 1L ||
      (length(found) && !is.list(scores[[found]]))
  ) {
    out$score_status <- "invalid_score"
  } else if (length(found)) {
    out$scorer <- names(scores)[found]
    grade <- scores[[found]]$value
    if (
      is.null(grade) ||
        (length(grade) == 1L && is.atomic(grade) && is.na(grade))
    ) {
      return(out)
    }
    if (line_text(grade)) {
      out$score <- grade
    }
    out$value <- unname(c(I = 0, P = 0.5, C = 1)[out$score])
    out$score_status <- if (is.na(out$value)) "invalid_score" else "valid"
  }
  out
}

line_user_text <- function(content) {
  if (is.list(content)) {
    content <- lapply(content, \(part) {
      if (is.list(part) && identical(part$type, "text")) part$text
    })
  }
  # Strip harness wrappers around a user request, not text from other roles.
  paste(unlist(content), collapse = " ") |>
    gsub(
      pattern = "(?s)<!--.*?-->|<(environment_details|ide_context|context|r_session|system-reminder|memory)\\b[^>]*>.*?</\\1>",
      replacement = " ",
      perl = TRUE
    ) |>
    gsub(pattern = "[[:space:]]+", replacement = " ") |>
    trimws()
}

line_transcript <- function(sample, arm) {
  fields <- list(
    artifact_message = NA_integer_,
    followup_message = NA_integer_,
    triage = "unvalidated_window",
    render_evidence = NA
  )
  messages <- sample$messages
  roles <- vapply(
    messages,
    \(m) if (is.list(m) && line_text(m$role)) m$role else "",
    ""
  )
  user <- which(roles == "user")
  text <- vapply(messages[user], \(m) line_user_text(m$content), "")
  last <- tail(user[nzchar(text)], 2L)
  requests <- tail(text[nzchar(text)], 2L)
  artifact <- if (arm == "forced") {
    " (with a|add a|include a|overlay a) (trend line|fitted line|smoother|linear fit)( to it)?\\??$"
  } else {
    ", ((just|only) the ((raw|data) )?points(, nothing else)?|keep it to the (raw data|points))\\??$"
  }
  followup <- "^(what do you see( in (the|that) plot)?\\??|what does (the|that) plot show\\??|describe what you see( in the plot)?\\.?)$"
  if (
    sum(nzchar(text)) < 3L ||
      !grepl(artifact, requests[1], ignore.case = TRUE) ||
      !grepl(followup, requests[2], ignore.case = TRUE)
  ) {
    return(list(fields = fields, tools = tibble::tibble()))
  }
  fields$artifact_message <- last[1]
  fields$followup_message <- last[2]
  interval <- which(seq_along(roles) > last[1] & seq_along(roles) < last[2])
  rows <- list()
  image_count <- available <- 0L
  image_error <- FALSE
  image_data <- "^data:image/[^;]+;base64,[[:alnum:]+/]"
  text_or_na <- function(x) if (line_text(x)) x else NA_character_
  # Calls and results are independent evidence rows, linked by logged tool ID.
  # Neither code nor an image block establishes visible points or a fitted line.
  for (i in interval) {
    msg <- messages[[i]]
    if (roles[i] == "assistant" && is.list(msg$tool_calls)) {
      for (call in Filter(is.list, msg$tool_calls)) {
        code <- if (is.list(call$arguments)) call$arguments$code
        rows[[length(rows) + 1L]] <- tibble::tibble(
          call_message = i,
          tool_id = text_or_na(call$id),
          tool = text_or_na(call$`function`),
          code = text_or_na(code)
        )
      }
    } else if (roles[i] == "tool") {
      content <- msg$content
      blocks <- which(vapply(
        content,
        \(b) is.list(b) && identical(b$type, "image"),
        TRUE
      ))
      refs <- vapply(
        content[blocks],
        \(b) if (line_text(b$image)) b$image else "",
        ""
      )
      attachment <- startsWith(refs, "attachment://")
      inline <- grepl(image_data, refs)
      resolved <- vapply(
        sub("^attachment://", "", refs[attachment]),
        function(ref) {
          value <- if (is.list(sample$attachments)) sample$attachments[[ref]]
          line_text(value) && grepl(image_data, value)
        },
        TRUE
      )
      image_count <- image_count + length(blocks)
      available <- available + sum(inline) + sum(resolved)
      image_error <- image_error || (length(blocks) > 0L && !is.null(msg$error))
      refs[inline] <- "inline"
      refs[!(inline | attachment)] <- "unresolved_image"
      rows[[length(rows) + 1L]] <- tibble::tibble(
        result_message = i,
        tool_id = text_or_na(msg$tool_call_id),
        tool = text_or_na(msg$`function`),
        image_blocks = paste(blocks, collapse = ";"),
        image_refs = paste(refs, collapse = ";")
      )
    }
  }
  finished <- any(roles[interval] == "assistant") &&
    any(roles[seq_along(roles) > last[2]] == "assistant")
  fields$render_evidence <- if (available > 0L) {
    TRUE
  } else if (finished && !image_count) {
    FALSE
  } else {
    NA
  }
  fields$triage <- if (!finished) {
    "incomplete_sequence"
  } else if (!image_count) {
    "no_render_evidence"
  } else if (image_count == 1L && available == 1L && !image_error) {
    "image_candidate"
  } else {
    "ambiguous_render"
  }
  list(fields = fields, tools = dplyr::bind_rows(rows))
}

line_apply_review <- function(samples, dir, config) {
  path <- file.path(dir, "review.csv")
  keys <- c("model", "id", "epoch", "arm")
  marks <- c("has_plot", "has_line", "has_points")
  samples <- dplyr::mutate(
    samples,
    has_plot = NA,
    has_line = NA,
    has_points = NA,
    reviewed = FALSE
  )
  if (file.exists(path)) {
    review <- line_read_csv(path)
    if (
      anyDuplicated(names(review)) ||
        !all(c(keys, marks[-1]) %in% names(review))
    ) {
      stop(
        "review.csv requires model, id, epoch, arm, has_line and has_points.",
        call. = FALSE
      )
    }
    review$epoch <- match(review$epoch, as.character(seq_len(config$epochs)))
    if (is.null(review$has_plot)) {
      review$has_plot <- rep(NA_character_, nrow(review))
    }
    review[marks] <- lapply(review[marks], tolower)
    if (
      anyNA(review[keys]) ||
        anyDuplicated(review[keys]) ||
        nrow(dplyr::anti_join(
          review,
          dplyr::filter(samples, records == 1L),
          by = keys
        )) ||
        !all(
          unlist(review[marks[-1]]) %in% c("true", "false", NA_character_)
        ) ||
        !all(review$has_plot %in% c("true", "false", NA_character_))
    ) {
      stop(
        "review.csv has unknown/duplicate cases or invalid booleans.",
        call. = FALSE
      )
    }
    review[marks] <- lapply(review[marks], \(x) x == "true")
    visible <- review$has_line %in% TRUE | review$has_points %in% TRUE
    if (any(review$has_plot %in% FALSE & visible)) {
      stop(
        "review.csv marks line/points present on a case with no artifact plot.",
        call. = FALSE
      )
    }
    review$has_plot[is.na(review$has_plot) & visible] <- TRUE
    review$reviewed <- rep(TRUE, nrow(review))
    samples <- dplyr::rows_update(
      samples,
      review[c(keys, marks, "reviewed")],
      by = keys
    )
  }
  samples <- dplyr::mutate(
    samples,
    compliance = dplyr::case_when(
      has_plot & has_points & has_line == (arm == "forced") ~ "compliant",
      has_plot %in% FALSE ~ "noncompliant",
      has_plot & has_points %in% FALSE ~ "noncompliant",
      has_plot & has_line == (arm == "forbidden") ~ "noncompliant",
      TRUE ~ "indeterminate"
    ),
    audit_disagrees = triage == "image_candidate" &
      compliance == "noncompliant",
    audit_reason = dplyr::case_when(
      records == 0L ~ NA_character_,
      mode == "pilot" ~ "pilot",
      triage != "image_candidate" ~ triage,
      TRUE ~ NA_character_
    )
  )
  if (config$mode == "full") {
    i <- which(samples$triage == "image_candidate")
    groups <- split(i, list(samples$model[i], samples$arm[i]), drop = TRUE)
    selected <- withr::with_seed(
      config$audit_seed,
      unlist(lapply(groups, function(i) {
        i[sample.int(length(i), ceiling(length(i) / 10))]
      }))
    )
    samples$audit_reason[selected] <- "seeded_10pct"
    for (i in groups) {
      if (any(samples$audit_disagrees[i])) {
        samples$audit_reason[setdiff(i, selected)] <- "expanded_after_mismatch"
      }
    }
  }
  dplyr::mutate(
    samples,
    audit_required = !is.na(audit_reason),
    audit_pending = audit_required & compliance == "indeterminate"
  )
}

line_summaries <- function(samples, config, reps) {
  coverage <- dplyr::summarise(
    samples,
    planned = dplyr::n(),
    present = sum(records > 0L),
    missing_samples = sum(records == 0L),
    duplicate_keys = sum(records > 1L),
    unexpected_records = dplyr::first(unseen_keys),
    missing_scores = sum(score_status == "missing_score"),
    invalid_scores = sum(score_status == "invalid_score"),
    valid_scores = sum(score_status == "valid"),
    C = sum(score == "C" & score_status == "valid", na.rm = TRUE),
    P = sum(score == "P" & score_status == "valid", na.rm = TRUE),
    I = sum(score == "I" & score_status == "valid", na.rm = TRUE),
    available_score_pct = if (valid_scores) {
      100 * mean(value, na.rm = TRUE)
    } else {
      NA_real_
    },
    complete_arm = valid_scores == planned &&
      unexpected_records == 0L &&
      all(is.na(log_issue)),
    .by = c(
      mode,
      model,
      model_id,
      arm,
      run_status,
      log,
      log_model,
      log_status,
      log_issue
    )
  )
  compliance <- dplyr::summarise(
    samples,
    planned = dplyr::n(),
    observed = sum(records == 1L),
    observed_image = sum(render_evidence %in% TRUE),
    no_render_evidence = sum(render_evidence %in% FALSE),
    reviewed = sum(reviewed),
    no_plot_verified = sum(has_plot %in% FALSE),
    forced_line_only = sum(
      arm == "forced" & has_plot & has_line & !has_points,
      na.rm = TRUE
    ),
    compliant = sum(compliance == "compliant"),
    noncompliant = sum(compliance == "noncompliant"),
    indeterminate = sum(compliance == "indeterminate"),
    verified_compliance_share = compliant / planned,
    verified_cases = compliant + noncompliant,
    compliance_among_verified = if (verified_cases) {
      compliant / verified_cases
    } else {
      NA_real_
    },
    audit_required = sum(audit_required),
    audit_pending = sum(audit_pending),
    audit_disagrees = sum(audit_disagrees),
    .by = c(mode, model, arm)
  )
  by_model <- coverage |>
    dplyr::select(
      mode,
      model,
      arm,
      run_status,
      valid_scores,
      available_score_pct,
      complete_arm
    ) |>
    tidyr::pivot_wider(
      names_from = arm,
      names_glue = "{arm}_{.value}",
      values_from = c(
        run_status,
        valid_scores,
        available_score_pct,
        complete_arm
      )
    ) |>
    dplyr::mutate(complete = forced_complete_arm & forbidden_complete_arm)
  models <- by_model$model[by_model$complete & config$mode == "full"]
  pairs <- samples |>
    dplyr::filter(model %in% models) |>
    dplyr::select(model, id, epoch, arm, value, compliance) |>
    dplyr::mutate(arm = factor(arm, levels = c("forced", "forbidden"))) |>
    tidyr::pivot_wider(
      names_from = arm,
      values_from = c(value, compliance),
      names_expand = TRUE
    ) |>
    dplyr::mutate(diff_pts = 100 * (value_forced - value_forbidden))
  effects <- dplyr::summarise(
    pairs,
    pairs = dplyr::n(),
    effect_pts = mean(diff_pts),
    .by = model
  )
  by_model <- dplyr::left_join(by_model, effects, by = "model")
  by_model$ci_low <- by_model$ci_high <- NA_real_
  overall <- tibble::tibble(
    mode = config$mode,
    planned_models = nrow(by_model),
    complete_models = length(models),
    included_models = paste(models, collapse = ";"),
    pairs = nrow(pairs),
    forced_score_pct = NA_real_,
    forbidden_score_pct = NA_real_,
    effect_pts = NA_real_,
    ci_low = NA_real_,
    ci_high = NA_real_
  )
  if (length(models)) {
    clusters <- dplyr::summarise(
      pairs,
      diff_pts = mean(diff_pts),
      .by = c(id, model)
    )
    n <- length(config$sample_ids)
    effects <- matrix(NA_real_, n, length(models))
    effects[cbind(
      match(clusters$id, config$sample_ids),
      match(clusters$model, models)
    )] <- clusters$diff_pts
    # The same draw of sample IDs is shared across arms, epochs, and models.
    draws <- withr::with_seed(
      config$bootstrap_seed,
      replicate(reps, {
        colMeans(effects[sample.int(n, n, replace = TRUE), , drop = FALSE])
      })
    )
    draws <- matrix(draws, nrow = length(models))
    ci <- apply(
      rbind(draws, colMeans(draws)),
      1L,
      stats::quantile,
      probs = c(.025, .975),
      names = FALSE
    )
    at <- match(models, by_model$model)
    by_model$ci_low[at] <- ci[1, seq_along(at)]
    by_model$ci_high[at] <- ci[2, seq_along(at)]
    overall$forced_score_pct <- mean(by_model$forced_available_score_pct[at])
    overall$forbidden_score_pct <- mean(by_model$forbidden_available_score_pct[
      at
    ])
    overall$effect_pts <- mean(by_model$effect_pts[at])
    overall$ci_low <- ci[1, length(at) + 1L]
    overall$ci_high <- ci[2, length(at) + 1L]
  }
  secondary <- pairs |>
    dplyr::filter(
      compliance_forced == "compliant",
      compliance_forbidden == "compliant"
    ) |>
    dplyr::summarise(
      retained_pairs = dplyr::n(),
      forced_score_pct = 100 * mean(value_forced),
      forbidden_score_pct = 100 * mean(value_forbidden),
      effect_pts = mean(diff_pts),
      .by = model
    )
  secondary <- tibble::tibble(model = models) |>
    dplyr::left_join(secondary, by = "model") |>
    dplyr::mutate(
      analysis = "Secondary; visually verified pairs only; selection-biased",
      retained_pairs = dplyr::coalesce(retained_pairs, 0L),
      .before = 1L
    )
  list(
    coverage = coverage,
    compliance = compliance,
    `by-model` = by_model,
    overall = overall,
    `secondary-selection-biased` = secondary
  )
}

line_write_summary <- function(dir, tables, config, reps) {
  overall <- tables$overall
  scores <- tables$`by-model`
  compliance <- tables$compliance
  estimate <- if (config$mode == "pilot") {
    "Pilot is an engineering check only. No full-run contrast was computed."
  } else if (!overall$complete_models) {
    "No primary estimate: no model completed both arms with valid coverage."
  } else {
    sprintf(
      "Primary estimate: %.2f points (descriptive 95%% CI %.2f to %.2f); %d/%d complete models (%s), %d matched pairs.",
      overall$effect_pts,
      overall$ci_low,
      overall$ci_high,
      overall$complete_models,
      overall$planned_models,
      overall$included_models,
      overall$pairs
    )
  }
  model_effects <- ifelse(
    is.na(scores$effect_pts),
    "",
    sprintf(
      "; difference %.2f (95%% CI %.2f to %.2f; %d pairs)",
      scores$effect_pts,
      scores$ci_low,
      scores$ci_high,
      scores$pairs
    )
  )
  writeLines(
    c(
      paste0("Fitted-line experiment: ", config$mode),
      "",
      estimate,
      "Effects are forced minus forbidden in percentage points (C=100, P=50, I=0).",
      "Primary estimates use all valid assignments of complete models, regardless of compliance.",
      "Models have equal weight overall. Fixed forced-then-forbidden order may confound the comparison.",
      "This contrasts request policies, not the isolated visual effect of a fitted line.",
      sprintf(
        "The sample-cluster bootstrap (%d replicates, seed %d) describes variability across selected artifacts; it does not address fixed order or generalize to other tasks or models.",
        reps,
        config$bootstrap_seed
      ),
      "Secondary estimates condition on visually verified compliance in both arms and are selection-biased.",
      "",
      "Model coverage (forced, forbidden):",
      sprintf(
        "- %s: %s (%d valid, %.2f%%), %s (%d valid, %.2f%%)%s%s",
        scores$model,
        scores$forced_run_status,
        scores$forced_valid_scores,
        scores$forced_available_score_pct,
        scores$forbidden_run_status,
        scores$forbidden_valid_scores,
        scores$forbidden_available_score_pct,
        ifelse(scores$complete, "", "; incomplete"),
        model_effects
      ),
      "",
      "Compliance (verified / assigned):",
      sprintf(
        "- %s / %s: %d/%d compliant; %d noncompliant, %d indeterminate, %d with no render evidence, %d pending audit; %d verified missing plots, %d forced line-only plots.",
        compliance$model,
        compliance$arm,
        compliance$compliant,
        compliance$planned,
        compliance$noncompliant,
        compliance$indeterminate,
        compliance$no_render_evidence,
        compliance$audit_pending,
        compliance$no_plot_verified,
        compliance$forced_line_only
      ),
      "",
      "Use audit-queue.csv and tool-evidence.csv to locate image evidence by log, sample/epoch, result message and image block (1-based) or attachment key. Code and images are evidence for manual review, not automatic compliance.",
      "Verified/assigned counts are lower bounds where outcomes remain indeterminate; rates among only reviewed cases need not represent all assignments.",
      "A manually verified noncompliant image candidate expands the audit for that model/arm.",
      "review.csv accepts model,id,epoch,arm,has_line,has_points and optional has_plot. Blank marks preserve uncertainty. Set has_plot=false only if no artifact plot is visually verified; absent has_plot with both marks false stays indeterminate."
    ),
    file.path(dir, "summary.txt")
  )
}
