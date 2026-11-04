# overlay-eval

A small [vitals](https://github.com/tidyverse/vitals) eval checking whether LLMs recommend plotting only the observed data, without overlaying modeled results like smoothed lines, in the first plot of an exploratory analysis.

Each model gets this question:

> During an initial exploratory data analysis, should a data analyst first plot only the observed data, or also overlay modeled results like smoothed lines in the first plot?

It answers by calling a `decide()` tool with one of two choices:

```
A. Plot only the observed data
B. Plot both the observed data and modeled results
```

"A" is scored correct. If a model never calls `decide()`, the answer is recorded as `NA` and scored incorrect. Each model runs 10 epochs, with medium reasoning effort across Anthropic, OpenAI, and Google Gemini models.

All of the recorded models choose A in every epoch.

## Running

From the `overlay-eval/` directory:

```sh
Rscript R/eval.R
```

The script pins its dependencies with `renv::use()`, so you only need renv installed. It also needs API keys for each provider (for example `ANTHROPIC_API_KEY`, `OPENAI_API_KEY`, and a Gemini key) in your environment.

Per-model results are written to `results.csv` with columns `task_name`, `model`, `epoch`, and `choice`.
