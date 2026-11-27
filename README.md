# Did AI coding tools change how GitHub is used? (STAT 405, Group 3)

Interrupted time series on **GH Archive**: all 24 hours of the 15th of every month, 2019–2024
(72 days, 1,728 hourly files, **112 GB compressed, 226 million events, 157 million commits**).

> This repo is a full local run of the same pipeline, used to preview results. The graded run
> must use the Statistics HPC (`slurm/`); counts are identical: the local processor reproduced the cluster's
> 2024-06-15 output exactly (all 25 keys).

## Answer

**No measurable boost in overall activity.** Pushes, pull requests and new repositories show no
jump or slope change at Copilot (Jun 2021) or ChatGPT (Nov 2022) once the COVID-era surge is accounted for.
What *did* change: commits **about** AI tools rose ~40x after ChatGPT, and bots grew from ~4% to ~26% of all events.

| Period | Days | Pushes/day | PRs opened/day | New repos/day | AI-mention commits per 10,000 | Bot share of events |
|---|---|---|---|---|---|---|
| Before AI tools (Jan 2019–Jun 2021) | 30 | 1.06M | 61k | 94k | 0.2 | 8.5% |
| After Copilot (Jul 2021–Nov 2022) | 16 | 1.49M | 82k | 157k | 0.3 | 17.6% |
| After ChatGPT (Dec 2022–Dec 2024) | 25 | 1.91M | 101k | 161k | 8.0 | 23.3% |

### Level jump at each launch (segmented regression on log counts, Newey-West 95% CI)

| Outcome | Copilot, trend model | Copilot, + COVID shift | ChatGPT, trend model | ChatGPT, + COVID shift |
|---|---|---|---|---|
| Pushes | −12.5% [−20, −4] | +6.7% [−3, 18] | −6.2% [−20, 11] | −6.1% [−20, 11] |
| Pull requests opened | −17.1% [−26, −8] | −0.3% [−15, 16] | −2.4% [−19, 18] | −2.4% [−19, 18] |
| New repositories | +13.7% [−14, 51] | +24.7% [−8, 69] | −0.7% [−30, 40] | −0.7% [−30, 40] |
| COVID shift (Mar 2020–Jun 2021) | | pushes +16% [8, 25], PRs +15% [4, 28] | | |

The "drop" at Copilot in the plain trend model disappears once the pandemic surge is modelled:
the pre-2021 trend (≈30%/year) was inflated by COVID, so projecting it forward overstates "normal" growth.

## Method

1. `process.py` (local) / `slurm/getDay.sh` (HPC): per day, drop `[bot]` accounts; count events by `type:action`,
   commits, commits whose message matches `copilot|chatgpt|gpt-?4|openai|\bclaude\b|codeium|cursor\.sh`
   (and per tool), bot events, logins ending in "bot", and hours downloaded.
2. `analysis.R`: one row per day; `log(count) ~ t + weekday` fit on pre-Copilot days and projected forward
   (prediction band); segmented model `+ copilot + t_copilot + chatgpt + t_chatgpt` on all days with
   Newey-West SEs (lag 3); sensitivity with a COVID-era level shift.
3. Assumptions checked: residual autocorrelation (lag-1 ACF 0.40 for pushes, Ljung-Box p = 0.001, hence
   Newey-West), weekday effects (weekends ~23% lower), data completeness (all 1,728 hours present).

**Data quality:** 2021-10-15 is excluded. All 24 files exist, but volume is flat at ~1/3 of normal with no
daily cycle (`results/Q_capture_gap.png`), so GH Archive under-recorded that day.

**Caveats:** one day per month (71 usable days); the AI regex mostly matches commits *about* AI APIs
("fix openai stream function"), not AI-written code, and includes false positives like dependency bumps;
GitHub's event payload lists at most 20 commits per push; COVID confounds the pre-period.

## Figures (`results/`)

| File | Shows |
|---|---|
| `A_pushes_raw.png` | Pushes per day 2019–2024 with launch dates |
| `D_event_mix.png` | Top 10 event types on 2024-06-15 |
| `E_bots.png` | Share of events by `[bot]` accounts |
| `F_ai_mentions.png` | AI-mention commits per 10,000, by tool |
| `G_method.png` | Interrupted time series sketch (illustrative) |
| `H_actual_vs_predicted.png` | Actual vs pre-Copilot projection with 95% prediction band |
| `I_jumps.png` | Level jumps with Newey-West CIs, both models |
| `Q_capture_gap.png` | The under-recorded day |
| `R_residual_acf.png` | Residual autocorrelation |

`C_speedup.png` (serial vs parallel) is produced only by the Slurm run (needs `timing.txt` from `sacct`).

## Reproduce

```bash
python process.py 20          # local: ~35 min on 24 cores, streams files, no disk use
Rscript analysis.R            # writes results/
# HPC: cd slurm && ./submit.sh   (72-job array, then combine.sh -> analysis.R)
```
