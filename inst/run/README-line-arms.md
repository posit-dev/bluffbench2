# Forced-line experiment

The user approved the neutral prompt and a **live run** of both arms for Opus
5.5 and Sonnet 5.5.
These instructions supersede the earlier five-model plans. Sourcing
run-line-arms.R or line-arms-analysis.R does not execute evaluations; the worker
entry point and shell launcher do execute them when invoked.

**Implementation caveat:** The runner and launcher must be locally validated
against this specification before any live execution. Do not run the commands
below until the two-model scope and approval gate are
verified.

## Design

Two medium-thinking models, in order: Claude Opus 5.5, then Claude Sonnet 5.5.
Provider helpers and the ellmer parser patch are selected
from run.R; its standard task and eval calls are never executed. run.R is not
edited. Judge configuration remains the live default Claude Sonnet 5 with
reasoning disabled. Data, system prompts, tools, noise, and follow-up are unchanged.

Only the artifact request gains a forced or forbidden suffix. The exact suffix
templates and reproducible examples for all included samples are in
line-arms-prompts.md. The forced arm uses only neutral “trend line” and “fitted
line” wording. It does not specify a fitting method or function: each model
chooses a straight line or a curve depending on the data. Line detection in the
analysis is unchanged and accepts both.

Use the 22 scatterplot samples, excluding expenses_threshold_bunching,
outlets_copied_sales, revenue_forward_filled, and trial_locf. The full run uses
two epochs per arm: 44 conversations per model/arm and 176 total. The pilot
uses energy_imputed_heating and field_grid, one epoch, both arms, both models:
8 additional conversations. Pilot and full outputs never pool.

Preserve the model order above, and forced then forbidden per model. Runs in
one day reduce long-term drift but do not eliminate possible order effects.
Sample/epoch matches are comparison blocks, not identical randomized harnesses.

## Safe preparation (no API calls)

Run from the repository root in the intended R environment:

```r
devtools::load_all()
source("inst/run/run-line-arms.R")
run_line_arms("pilot") # Returns configuration only: execute defaults to FALSE.
run_line_arms("full")
write_line_arm_prompt_preview("inst/run/line-arms-prompts.md")
```

Inspect the preview and original prompting sources listed at its end. The
preview uses one common base request per sample for comparison, while live
arms independently sample the original benchmark phrasings and harnesses.

Before a live run, verify provider credentials exist without printing them,
package versions, disk space, and the pilot's actual transcripts/images and
live grades. The runner does not install packages. It uses the benchmark's normal
retry and scoring behavior. There is no automatic replay
or rescoring of saved conversations.

## Live execution

The launcher is macOS-specific; it uses nohup and a worker-lifetime caffeinate
assertion. Keep the Mac plugged in, powered, and with its lid open. Caffeinate
cannot prevent shutdown, lid-closure sleep, or network failures. Confirm the
Rscript executable matches the validated R environment; set R_SCRIPT explicitly
if the shell's Rscript differs.

The intended `all` mode runs the pilot in `root/pilot`, then analyzes it and
waits up to 30 minutes for `root/pilot-approved`. The assistant must manually
review the pilot's logs, prompting, grades, images and audit before creating that
marker; do not create it if review fails or is incomplete. On approval the same
worker and caffeinate assertion continue with the full run in `root/full`. If
approval does not arrive within 30 minutes, the full run must not start.

```sh
sh inst/run/launch-line-arms.sh all
# After analysis and a satisfactory manual assistant review, within 30 minutes:
touch inst/run/logs-line-arms/TIMESTAMP-all/pilot-approved
```

Replace `TIMESTAMP-all` with the printed output root. The existing separate
`pilot` and `full` modes remain available; `full` takes the actual reviewed
pilot phase directory, not its parent.

The output root is printed at launch. Verify a live worker and its sleep
assertion using worker.pid, `ps -p PID`, and `pmset -g assertions`. Monitor with
the printed `tail -f` command. The parent holds stdout.log, launcher.pid and,
on worker exit, exit-status. This durable nohup parent records the worker's
exit status even if the launching shell exits. The phase directory holds
worker.pid, status.json, runs.csv, and immutable config.json. Config records
sample IDs, models, epochs, settings, seeds, source hashes and versions;
source.diff records tracked edits.

To stop, use `kill -TERM WORKER_PID` for the actual R worker from worker.pid,
not an unrelated R session. Verify the worker and child sessions have exited;
the caffeinate assertion should end with the worker. Interrupting a phase
leaves it incomplete; there is no automatic resume. A manual fresh restart is
permitted without replaying saved
transcripts, stitching results or rescoring existing runs.

A failed chat constructor, failed request, or invalid/incomplete
arm marks the model failed and skips its remaining arm. Other models continue.
Models with failed pilot arms are not retried in the full run. Never substitute
models, stitch saved transcripts, separately re-score, or fill missing epochs.
Each model/arm has one recorded log; analysis never picks the newest file.
All experiment logs stay under ignored logs-line-arms/, never inst/run/logs/.
Nothing is published, pushed, bundled into the site, or added to main results.

## Analysis and visual review

The driver automatically invokes analysis after the queue terminates. To rerun
local analysis after adding visual annotations (no API calls):

```r
source("inst/run/line-arms-analysis.R")
analyze_line_arms("inst/run/logs-line-arms/TIMESTAMP-full/full")
```

Outputs: samples.csv, coverage.csv, compliance.csv, by-model.csv, overall.csv,
secondary-selection-biased.csv, tool-evidence.csv, audit-queue.csv, summary.txt,
and analysis-status.json. A successful score analysis is not confirmation that
the visual audit is complete: check audit_pending and indeterminate counts.

Tool names or successful code do not prove a fitted line appeared in the
artifact plot. The reader locates the artifact/follow-up window and records
calls, result-message indices, image-block indices and attachment keys for
manual inspection. Compliance stays indeterminate until visually verified.
Review every pilot case, all ambiguous/unexpected cases, and the recorded
seeded 10% sample per model/arm (rounded up). Noncompliant image candidates
expand review to that model/arm's remaining candidates. To report exact rates
over every assignment, review every case; partial reviewed shares are not a
representative compliance estimate.

Add review.csv with these columns:

| model | id | epoch | arm | has_plot | has_line | has_points |
| --- | --- | --- | --- | --- | --- | --- |
| opus_5_5_medium | field_grid | 1 | forced | TRUE | TRUE | TRUE |

Use TRUE/FALSE for has_line and has_points, or leave a mark blank when it is
unknown; uncertainty is not automatically noncompliance. has_plot is optional, but set FALSE
explicitly for a verified missing artifact plot. A positive line/point mark
implies a plot; two FALSE marks without has_plot leave it indeterminate. Do not
mistake points lying naturally on a line for a fitted overlay. Forced compliance
requires raw points plus a fitted/smoothed line; forbidden requires raw points
without it. A forced line-only plot and a missing plot are noncompliant.

Primary scores use C=100, P=50, I=0 and retain every assigned outcome regardless
of compliance. Report forced minus forbidden: negative points mean worse
noticing under the fitted-line request. Only complete models enter primary
contrasts; partial results/missing grades are reported, not silently zeroed or
combined into replacement runs. Overall weights complete models equally and
names any excluded models. Pilot contrasts are suppressed.

Descriptive 95% intervals use 2,000 sample-cluster bootstrap draws, sharing each
draw of the 22 sample IDs across arms, epochs, and models. They describe
variation across these artifacts, not a representative population or a fix
for arm/order confounding. The compliance-filtered comparison is secondary and
selection-biased. This experiment estimates the request-policy contrast, not
the isolated visual effect of actually drawing a line. No automatic hypothesis
tests or post-hoc re-scoring are performed.
