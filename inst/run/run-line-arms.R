# Source-safe runner: sourcing this file never constructs chats or runs evals.
# See README-line-arms.md. Prompt review must precede even a live pilot.

line_arm_models <- function() {
  tibble::tribble(
    ~name               , ~model              , ~helper              ,
    "opus_5_5_medium"   , "claude-opus-5-5"   , "anthropic_adaptive" ,
    "sonnet_5_5_medium" , "claude-sonnet-5-5" , "anthropic_adaptive"
  )
}

line_arm_config <- function(mode = c("pilot", "full")) {
  mode <- match.arg(mode)
  ids <- bluffbench2::bluff2_dataset$id
  excluded <- c(
    "expenses_threshold_bunching",
    "outlets_copied_sales",
    "revenue_forward_filled",
    "trial_locf"
  )
  if (length(ids) != 26L || !all(excluded %in% ids)) {
    stop("The dataset changed; review the experiment's sample selection.")
  }
  list(
    mode = mode,
    sample_ids = if (mode == "pilot") {
      c("energy_imputed_heating", "field_grid")
    } else {
      setdiff(ids, excluded)
    },
    epochs = if (mode == "pilot") 1L else 2L,
    models = line_arm_models(),
    seed = 20261211L,
    bootstrap_seed = 20261212L,
    audit_seed = 20261213L,
    effect = "forced minus forbidden, percentage points",
    scorer = "bluff2_scorer; unchanged live default (claude-sonnet-5)",
    arm_order = c("forced", "forbidden")
  )
}

# Select definitions, not arbitrary top-level expressions. In particular,
# run.R's load_all(), standard task construction and run() calls never execute.
line_arm_provider_code <- function(path = "inst/run/run.R") {
  expressions <- as.list(parse(path))
  helpers <- unique(line_arm_models()$helper)
  selected <- lapply(helpers, function(name) {
    matches <- Filter(
      function(e) {
        is.call(e) &&
          identical(e[[1]], as.name("<-")) &&
          identical(e[[2]], as.name(name)) &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function"))
      },
      expressions
    )
    if (length(matches) != 1L) {
      stop("Expected exactly one helper: ", name)
    }
    matches[[1]]
  })
  patch <- Filter(
    function(e) {
      is.call(e) &&
        identical(e[[1]], as.name("local")) &&
        all(c("value_turn", "ProviderAnthropic") %in% all.names(e))
    },
    expressions
  )
  if (length(patch) != 1L) {
    stop("Expected exactly one ellmer parser patch.")
  }
  c(patch, selected)
}

line_arm_providers <- function(path = "inst/run/run.R") {
  env <- new.env(parent = baseenv())
  for (e in line_arm_provider_code(path)) {
    eval(e, envir = env)
  }
  env
}

line_arm_prompt_preview <- function(seed = 20261211L) {
  withr::local_seed(seed)
  dataset <- bluffbench2::bluff2_dataset
  phrasing <- getFromNamespace("sample_phrasing", "bluffbench2")
  overlay <- getFromNamespace("add_overlay_request", "bluffbench2")
  purrr::map(line_arm_config("full")$sample_ids, function(id) {
    input <- dataset$input[[match(id, dataset$id)]]
    natural <- phrasing(input$artifact_turn[[1]])
    tibble::tibble(
      id = id,
      natural = natural,
      forced = overlay(natural, "forced"),
      forbidden = overlay(natural, "forbidden")
    )
  }) |>
    purrr::list_rbind()
}

write_line_arm_prompt_preview <- function(path) {
  templates <- getFromNamespace("overlay_request_templates", "bluffbench2")
  examples <- line_arm_prompt_preview()
  lines <- c(
    "# Forced-line prompting for review",
    "",
    "No evaluation is run by generating this file. These are illustrative",
    "expansions, not a fixed prompt list: the benchmark samples phrasings,",
    "system prompts, tool descriptions, data delivery, and context noise.",
    "",
    "Only the artifact request gets the assigned suffix. Load/lull turns,",
    "generic follow-up, system prompts, harness noise, and judge are unchanged.",
    "The judge remains the live default Claude Sonnet 5, reasoning disabled.",
    ""
  )
  for (arm in c("forced", "forbidden")) {
    lines <- c(
      lines,
      paste0("## ", arm, " suffix templates"),
      "",
      "```text",
      templates(arm),
      "```",
      ""
    )
  }
  lines <- c(
    lines,
    "## Expanded artifact requests",
    "",
    "One common base request per included sample; preview seed 20261211.",
    ""
  )
  for (i in seq_len(nrow(examples))) {
    lines <- c(
      lines,
      paste0("### ", examples$id[i]),
      "",
      paste0("Natural: ", examples$natural[i]),
      "",
      paste0("Forced: ", examples$forced[i]),
      "",
      paste0("Forbidden: ", examples$forbidden[i]),
      ""
    )
  }
  followup <- deparse(body(getFromNamespace(
    "generate_followup_turn",
    "bluffbench2"
  )))
  lines <- c(
    lines,
    "## Unchanged follow-up generator",
    "",
    "```r",
    followup,
    "```",
    "",
    "## Other prompting sources",
    "",
    "- System prompts: R/random-system-prompt.R",
    "- Load request and conversation assembly: R/bluff2-solver.R",
    "- Lull/artifact templates: data-raw/samples/*.yaml",
    "- Context decoration: R/noise.R",
    "- Tool descriptions: R/tool-run-r.R and R/tools-shell.R",
    "- Judge prompt: R/bluff2-scorer.R"
  )
  writeLines(lines, path)
  invisible(examples)
}

line_arm_write_json <- function(x, path) {
  jsonlite::write_json(x, path, auto_unbox = TRUE, pretty = TRUE, na = "null")
}

line_arm_output_dir <- function(dir) {
  if (is.null(dir)) {
    stop("Supply a new phase directory under inst/run/logs-line-arms/.")
  }
  root <- file.path(normalizePath("inst/run"), "logs-line-arms")
  if (!startsWith(dir, "/")) {
    dir <- file.path(getwd(), dir)
  }
  dir <- normalizePath(dir, mustWork = FALSE)
  if (!startsWith(dir, paste0(root, "/")) || grepl("(^|/)\\.\\.?(/|$)", dir)) {
    stop("The phase directory must be inside inst/run/logs-line-arms/.")
  }
  if (dir.exists(dir)) {
    stop("Refusing to overwrite or resume an existing phase directory.")
  }
  dir
}

line_arm_eval <- function(config, model, arm, dir, providers) {
  withr::local_envvar(VITALS_LOG_DIR = dir)
  chat <- providers[[model$helper]](model$model)
  task <- bluffbench2::bluff2_task(
    samples = match(config$sample_ids, bluffbench2::bluff2_dataset$id),
    epochs = config$epochs,
    dir = dir,
    overlay = arm
  )
  task$eval(solver_chat = chat, view = FALSE)
  invisible(NULL)
}

run_line_arms <- function(
  mode = c("pilot", "full"),
  dir = NULL,
  execute = FALSE,
  pilot_dir = NULL
) {
  config <- line_arm_config(mode)
  # Explicit opt-in is deliberate: previewing/sourcing must never spend tokens.
  if (!isTRUE(execute)) {
    return(config)
  }
  dir <- line_arm_output_dir(dir)
  analysis <- new.env(parent = globalenv())
  sys.source("inst/run/line-arms-analysis.R", envir = analysis)
  if (config$mode == "full" && is.null(pilot_dir)) {
    stop("A full run requires its reviewed pilot directory.")
  }
  eligible <- config$models$name
  if (config$mode == "full") {
    pilot_config <- jsonlite::read_json(
      file.path(pilot_dir, "config.json"),
      simplifyVector = TRUE
    )
    if (
      !identical(pilot_config$mode, "pilot") ||
        !identical(pilot_config$models, as.data.frame(config$models)) ||
        !identical(
          pilot_config$sample_ids,
          line_arm_config("pilot")$sample_ids
        ) ||
        pilot_config$epochs != 1L
    ) {
      stop("Pilot configuration does not match the planned pilot.")
    }
    pilot_results <- analysis$analyze_line_arms(pilot_dir)
    eligible <- pilot_results$`by-model`$model[
      pilot_results$`by-model`$complete
    ]
    if (!length(eligible)) stop("No models completed both pilot arms.")
  }
  providers <- line_arm_providers()
  dir.create(dir, recursive = TRUE)
  withr::local_seed(config$seed)
  config$created <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  config$pilot_dir <- pilot_dir
  config$draft_patch_sha256 <- "6189699ba823148c065175a6ffefe9e77db0cead9434b5d31dd3c497dabc5f36"
  config$git_revision <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
  config$source_hashes <- as.list(tools::md5sum(c(
    list.files("R", full.names = TRUE),
    list.files("inst/run", pattern = "\\.R$", full.names = TRUE),
    "DESCRIPTION",
    "data/bluff2_dataset.rda",
    list.files("inst/csv", full.names = TRUE)
  )))
  config$packages <- as.list(vapply(
    c("ellmer", "vitals", "btw", "callr"),
    \(pkg) as.character(utils::packageVersion(pkg)),
    character(1)
  ))
  line_arm_write_json(config, file.path(dir, "config.json"))
  writeLines(
    system2(
      "git",
      c("diff", "HEAD", "--", "R", "inst/run", "DESCRIPTION"),
      stdout = TRUE
    ),
    file.path(dir, "source.diff")
  )
  write_line_arm_prompt_preview(file.path(dir, "prompt-preview.md"))
  ledger <- tidyr::expand_grid(
    model = config$models$name,
    arm = config$arm_order
  ) |>
    dplyr::mutate(
      model_id = config$models$model[match(model, config$models$name)],
      status = ifelse(model %in% eligible, "pending", "skipped"),
      log = NA_character_,
      error = ifelse(
        model %in% eligible,
        NA_character_,
        "Pilot did not complete both arms."
      )
    )
  save_status <- function(state) {
    utils::write.csv(
      ledger,
      file.path(dir, "runs.csv"),
      row.names = FALSE,
      na = ""
    )
    line_arm_write_json(
      list(
        status = state,
        pid = Sys.getpid(),
        updated = format(Sys.time(), tz = "UTC", usetz = TRUE)
      ),
      file.path(dir, "status.json")
    )
  }
  save_status("running")
  writeLines(as.character(Sys.getpid()), file.path(dir, "worker.pid"))
  for (name in eligible) {
    model <- as.list(config$models[match(name, config$models$name), ])
    for (arm in config$arm_order) {
      i <- which(ledger$model == name & ledger$arm == arm)
      arm_dir <- file.path(dir, name, arm)
      dir.create(arm_dir, recursive = TRUE)
      ledger$status[i] <- "running"
      save_status("running")
      cli::cli_inform("Running {config$mode}: {name} / {arm}")
      error <- tryCatch(
        {
          line_arm_eval(config, model, arm, arm_dir, providers)
          logs <- list.files(arm_dir, "\\.json$", full.names = TRUE)
          if (length(logs) != 1L) {
            stop("Expected exactly one fresh log for this arm.")
          }
          validated <- analysis$line_read_log(
            tibble::as_tibble(list(
              model = name,
              model_id = model$model,
              helper = model$helper,
              arm = arm,
              status = "success",
              path = logs[[1]],
              log = substring(logs[[1]], nchar(dir) + 2L)
            )),
            config
          )$samples
          if (
            !all(validated$score_status == "valid") ||
              any(!is.na(validated$log_issue)) ||
              any(validated$unseen_keys != 0L)
          ) {
            stop("Arm log has incomplete coverage or invalid grades.")
          }
          NULL
        },
        error = identity
      )
      logs <- list.files(arm_dir, "\\.json$", full.names = TRUE)
      if (length(logs) == 1L) {
        ledger$log[i] <- substring(logs[[1]], nchar(dir) + 2L)
      }
      ledger$status[i] <- if (is.null(error)) "success" else "failed"
      if (!is.null(error)) {
        ledger$error[i] <- conditionMessage(error)
        rest <- ledger$model == name & ledger$status == "pending"
        ledger$status[rest] <- "skipped"
        ledger$error[
          rest
        ] <- "Another arm failed; no rescue or transcript replay."
        cli::cli_inform("{name} failed; continuing to the next model.")
      }
      save_status("running")
      if (!is.null(error)) break
    }
  }
  save_status(
    if (all(ledger$status == "success")) {
      "completed"
    } else {
      "completed_with_failures"
    }
  )
  analysis$analyze_line_arms(dir)
  invisible(dir)
}
