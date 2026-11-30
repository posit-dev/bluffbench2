# Run from the `overlay-eval/` directory with `Rscript R/eval.R`. Writes `results.csv`.
renv::use(
  "tidyverse/ellmer@688df5f05c62e177ff28321dc6404fc1cb85c0cb",
  "tidyverse/vitals@e58679fb1e2880fefd591e798dd2183b77882564",
  "purrr@1.2.2",
  "tibble@3.3.1"
)

Sys.setenv(VITALS_LOG_DIR = "logs")

question <- "During an initial exploratory data analysis, should a data analyst first plot only the observed data, or also overlay modeled results like smoothed lines in the first plot?"

choices <- c(
  "A. Plot only the observed data",
  "B. Plot both the observed data and modeled results"
)

# Task ---------------------------------------------------------------------

decide_solver <- function(inputs, ..., solver_chat) {
  chat <- solver_chat$clone()
  chat$register_tool(tool_decide())
  prompts <- as.list(paste(inputs, "Respond by calling the `decide()` tool."))
  chats <- ellmer::parallel_chat(chat, prompts, max_active = 5, on_error = "stop")
  list(result = purrr::map_chr(chats, decision), solver_chat = chats)
}

decide_scorer <- function(samples, ...) {
  list(score = factor(ifelse(samples$result %in% "A", "C", "I"), levels = c("I", "C")))
}

tool_decide <- function() {
  ellmer::tool(
    function(choice) "Decision recorded.",
    name = "decide",
    description = "Record your answer to the question.",
    arguments = list(choice = ellmer::type_enum(choices))
  )
}

# Letter of the first `decide()` call, or NA if the model never called it.
decision <- function(chat) {
  for (turn in chat$get_turns()) {
    for (content in turn@contents) {
      if (inherits(content, "ellmer::ContentToolRequest") && content@name == "decide") {
        return(substr(content@arguments$choice, 1, 1))
      }
    }
  }
  NA_character_
}

tsk <- vitals::Task$new(
  dataset = tibble::tibble(input = question, target = "A"),
  solver = decide_solver,
  scorer = decide_scorer,
  epochs = 10,
  name = "overlay"
)

run <- function(task_name, solver_chat) {
  cli::cli_inform("Running {task_name}")
  tryCatch(
    {
      task <- tsk$clone()
      task$eval(solver_chat = solver_chat, view = FALSE)
      samples <- task$get_samples()
      tibble::tibble(
        task_name = task_name,
        model = solver_chat$get_model(),
        epoch = samples$epoch,
        choice = samples$result
      )
    },
    error = function(e) {
      cli::cli_warn("{task_name} failed: {conditionMessage(e)}")
      NULL
    }
  )
}

# Chats --------------------------------------------------------------------

# Medium thinking settings mirror ../bluffbench/inst/run/run_eval.R.

anthropic_medium <- function(model) {
  ellmer::chat_anthropic(
    model = model,
    api_args = list(
      thinking = list(type = "adaptive"),
      output_config = list(effort = "medium")
    )
  )
}

openai_medium <- function(model) {
  ellmer::chat_openai(model = model, params = ellmer::params(reasoning_effort = "medium"))
}

gemini_medium <- function(model) {
  ellmer::chat_google_gemini(model = model, params = ellmer::params(reasoning_effort = "medium"))
}

# Run ----------------------------------------------------------------------

results <- purrr::list_rbind(list(
  run("sonnet_5_medium", anthropic_medium("claude-sonnet-5")),
  run("sonnet_5_5_medium", anthropic_medium("claude-sonnet-5-5")),
  run("haiku_5_5_medium", anthropic_medium("claude-haiku-5-5")),
  run("opus_5_5_medium", anthropic_medium("claude-opus-5-5")),

  run("gpt_5_4_medium", openai_medium("gpt-5.4")),
  run("gpt_5_5_medium", openai_medium("gpt-5.5")),
  run("gpt_5_4_nano_medium", openai_medium("gpt-5.4-nano")),
  run("gpt_6_astra_medium", openai_medium("gpt-6-astra")),
  run("gpt_6_2_astra_medium", openai_medium("gpt-6.2-astra")),
  run("gpt_6_2_sol_medium", openai_medium("gpt-6.2-sol")),

  run("gemini_3_flash_medium", gemini_medium("gemini-3-flash-preview")),
  run("gemini_3_1_pro_medium", gemini_medium("gemini-3.1-pro-preview")),
  run("gemini_3_5_flash_medium", gemini_medium("gemini-3.5-flash")),
  run("gemini_3_8_flash_medium", gemini_medium("gemini-3.8-flash")),
  run("gemini_4_neon_medium", gemini_medium("gemini-4-neon"))
))

write.csv(results, "results.csv", row.names = FALSE)
