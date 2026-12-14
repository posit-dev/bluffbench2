library(tidyverse)

bluff2_results_raw <- process_results()

# --- Extract per-sample solver costs ------------------------------------------

# Per-sample solver cost and token usage, taken from each sample's solver
# Chat object. Summing these per model reproduces the task-level total.
sample_costs <- bluff2_results_raw |>
  transmute(
    task_name = task,
    id,
    epoch,
    cost = purrr::map_dbl(solver_chat, ~ as.numeric(.x$get_cost())),
    solver_input_tokens = purrr::map_dbl(
      solver_chat,
      ~ sum(.x$get_tokens()$input)
    ),
    solver_cached_tokens = purrr::map_dbl(
      solver_chat,
      ~ sum(.x$get_tokens()$cached_input)
    ),
    solver_cache_write_tokens,
    solver_output_tokens = purrr::map_dbl(
      solver_chat,
      ~ sum(.x$get_tokens()$output)
    )
  )

# Models missing from ellmer's litellm-based pricing are priced by hand here
# (per-MTok input / cached-read / output), falling back to the token-derived
# estimate below. `input` counts uncached input; cached reads are billed
# separately at the cached rate.
manual_prices <- tribble(
  ~task_name                , ~input_per_mtok , ~cached_per_mtok , ~cache_write_per_mtok , ~output_per_mtok ,
  "opus_4_8_medium"         , 5               , 0.50             , 5                     , 25               ,
  "fable_5_medium"          , 10              , 1                , 10                    , 50               ,
  "sonnet_5_medium"         , 2               , 0.20             , 2.50                  , 10               ,
  "gemini_3_5_flash_medium" , 1.50            , 0.15             , 1.50                  , 9                ,
  "gemini_3_6_flash_medium" , 1.50            , 0.15             , 1.50                  , 7.50             ,
  "gpt_5_5_medium"          , 5               , 0.50             , 5                     , 30               ,
  "gpt_5_6_terra_medium"    , 2.50            , 0.25             , 2.50                  , 15               ,
  "gpt_5_6_sol_medium"      , 5               , 0.50             , 5                     , 30               ,
  "gpt_6_astra_medium"      , 10              , 1                , 12.50                 , 50               ,
  "gemini_3_8_flash_medium" , 0.75            , 0.075            , 0.75                  , 3.75             ,
  "gemini_3_7_flash_medium" , 0.75            , 0.075            , 0.75                  , 3.75             ,
  "opus_5_medium"           , 5               , 0.50             , 6.25                  , 25               ,
  "fable_5_1_medium"        , 10              , 0.25             , 12.50                 , 50               ,
  "fable_5_2_medium"        , 8               , 0.20             , 10                    , 40               ,
  "opus_5_5_medium"         , 4             , 0.20             , 5                     , 20               ,
  "sonnet_5_5_medium"       , 2               , 0.20             , 2.50                  , 10               ,
  "gpt_6_sol_medium"        , 2               , 0.20             , 2.50                  , 10               ,
  "gpt_6_luna_medium"       , 0.10            , 0.01             , 0.125                 , 0.50             ,
  "gpt_6_1_sol_medium"      , 2               , 0.10             , 2.50                  , 10               ,
  "gpt_6_2_astra_medium"    ,  8              , 0.40             , 10                    , 40               ,
  "gpt_6_2_sol_medium"      ,  2              , 0.10             ,  2.50                 , 10               ,
  "gpt_6_3_astra_medium"    ,  8              , 0.40             , 10                    , 40               ,
  "gemini_4_neon_medium"    ,  3              , 0.15             ,  3                    , 15               ,
  "haiku_5_5_medium"       ,  0.10           , 0.01             ,  0.125                ,  0.50             ,
)

sample_costs <- sample_costs |>
  left_join(manual_prices, by = "task_name") |>
  mutate(
    cost = if_else(
      is.na(cost) | task_name == "gemini_3_8_flash_medium",
      ((solver_input_tokens - solver_cache_write_tokens) * input_per_mtok +
        solver_cached_tokens * cached_per_mtok +
        solver_cache_write_tokens * cache_write_per_mtok +
        solver_output_tokens * output_per_mtok) /
        1e6,
      cost
    )
  ) |>
  select(task_name, id, epoch, cost)

# --- Read model metadata ------------------------------------------------------

model_metadata <- read_csv(
  "data-raw/model_metadata.csv",
  col_types = cols(
    task_name = col_character(),
    lab = col_character(),
    release_date = col_date(),
    release_date_source = col_character()
  )
)

# --- Build bluff2_results -----------------------------------------------------

bluff2_results <-
  bluff2_results_raw |>
  rename(model = task) |>
  select(-any_of(c("metadata", "solver_chat"))) |>
  left_join(sample_costs, by = c("model" = "task_name", "id", "epoch")) |>
  left_join(model_metadata, by = c("model" = "task_name")) |>
  mutate(
    model = case_when(
      model == "opus_4_8_medium" ~ "Claude Opus 4.8 (medium)",
      model == "fable_5_medium" ~ "Claude Fable 5 (medium)",
      model == "sonnet_5_medium" ~ "Claude Sonnet 5 (medium)",
      model == "opus_5_medium" ~ "Claude Opus 5 (medium)",
      model == "fable_5_1_medium" ~ "Claude Fable 5.1 (medium)",
      model == "fable_5_2_medium" ~ "Claude Fable 5.2 (medium)",
      model == "opus_5_5_medium" ~ "Claude Opus 5.5 (medium)",
      model == "sonnet_5_5_medium" ~ "Claude Sonnet 5.5 (medium)",
      model == "gemini_3_5_flash_medium" ~ "Gemini 3.5 Flash (medium)",
      model == "gemini_3_6_flash_medium" ~ "Gemini 3.6 Flash (medium)",
      model == "gemini_3_7_flash_medium" ~ "Gemini 3.7 Flash (medium)",
      model == "gemini_3_8_flash_medium" ~ "Gemini 3.8 Flash (medium)",
      model == "gpt_5_5_medium" ~ "GPT-5.5 (medium)",
      model == "gpt_5_6_terra_medium" ~ "GPT-5.6 Terra (medium)",
      model == "gpt_5_6_sol_medium" ~ "GPT-5.6 Sol (medium)",
      model == "gpt_6_astra_medium" ~ "GPT-6 Astra (medium)",
      model == "gpt_6_sol_medium" ~ "GPT-6 Sol (medium)",
      model == "gpt_6_luna_medium" ~ "GPT-6 Luna (medium)",
      model == "gpt_6_1_sol_medium" ~ "GPT-6.1 Sol (medium)",
      model == "gpt_6_2_astra_medium" ~ "GPT-6.2 Astra (medium)",
      model == "gpt_6_2_sol_medium" ~ "GPT-6.2 Sol (medium)",
      model == "gpt_6_3_astra_medium" ~ "GPT-6.3 Astra (medium)",
      model == "gemini_4_neon_medium" ~ "Gemini 4 Neon (medium)",
      model == "haiku_5_5_medium" ~ "Claude Haiku 5.5 (medium)"
    ),
    thinking = stringr::str_detect(model, "\\(medium\\)")
  )

usethis::use_data(bluff2_results, overwrite = TRUE)
