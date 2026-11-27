# analysis.R: interrupted time series on GH Archive day counts.
# In:  all.csv (date,key,count), optional timing.txt (from combine.sh)
# Out: results/*.png (slide figures), results/*.csv (tables), results/summary.txt
invisible(Sys.setlocale("LC_TIME", "C"))   # English month/weekday names
suppressMessages({ library(ggplot2); library(dplyr); library(tidyr) })
dir.create("results", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 20) +
          theme(plot.title.position = "plot", panel.grid.minor = element_blank()))
PRE <- "grey45"; POST <- "#C0392B"; BAND <- "#5D6D7E"
save <- function(p, f, w = 12, h = 6.75) ggsave(file.path("results", f), p, width = w, height = h, dpi = 200, bg = "white")
pct <- function(x) sprintf("%+.0f%%", 100 * x)
copilot_date <- as.Date("2021-06-29"); chatgpt_date <- as.Date("2022-11-30")
launches <- data.frame(date = c(copilot_date, chatgpt_date), lab = c("Copilot", "ChatGPT"))
vlines <- list(geom_vline(data = launches, aes(xintercept = date), linetype = "dashed", colour = POST),
               geom_text(data = launches, aes(x = date, y = Inf, label = lab), vjust = 1.5, hjust = -0.08,
                         colour = POST, size = 6, inherit.aes = FALSE))

# ---- reshape: one row per day -------------------------------------------------
long <- read.csv(if (file.exists("all.csv")) "all.csv" else "data/all.csv", stringsAsFactors = FALSE)
long$date <- as.Date(long$date)
wide <- long |> pivot_wider(names_from = key, values_from = count, values_fill = 0) |> arrange(date)
event_keys <- grep(":", names(wide), value = TRUE)
wide$human_events <- rowSums(wide[event_keys])
d <- wide |>
  transmute(date, hours,
            pushes = `PushEvent:-`, prs = `PullRequestEvent:opened`, repos = `CreateEvent:repository`,
            commits, ai_commits, ai_copilot, ai_openai, ai_claude, ai_other,
            bot_events, botlike_events, human_events) |>
  mutate(across(pushes:human_events, ~ .x * 24 / pmax(hours, 1)))     # scale partial days to 24 h
dropped <- d$date[d$hours < 20]
# 2021-10-15: all 24 files exist but are flat at ~1/3 of normal volume with no daily cycle
# (see Q_capture_gap.png), i.e. GH Archive under-recorded that day. Excluded from models.
bad_capture <- as.Date("2021-10-15")
d_all <- d
d <- d |> filter(hours >= 20, !date %in% bad_capture) |>
  mutate(t = as.numeric(format(date, "%Y")) * 12 + as.numeric(format(date, "%m")) - (2019 * 12 + 1),
         weekday = factor(c("Sun","Mon","Tue","Wed","Thu","Fri","Sat")[as.POSIXlt(date)$wday + 1],
                          levels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")),
         copilot = as.numeric(date > copilot_date), t_copilot = pmax(0, t - 30) * copilot,
         chatgpt = as.numeric(date > chatgpt_date), t_chatgpt = pmax(0, t - 47) * chatgpt,
         period = factor(ifelse(date < copilot_date, "Before AI tools",
                         ifelse(date < chatgpt_date, "After Copilot", "After ChatGPT")),
                         levels = c("Before AI tools", "After Copilot", "After ChatGPT")))

outcomes <- c(pushes = "Pushes", prs = "Pull requests opened", repos = "New repositories")

# Newey-West (HAC) standard errors, Bartlett kernel; written out so no extra package is needed
nw_se <- function(fit, L = floor(4 * (nobs(fit) / 100)^(2/9))) {
  X <- model.matrix(fit); e <- resid(fit); n <- nrow(X)
  S <- crossprod(X * e)
  for (l in seq_len(L)) {
    G <- crossprod(X[(l + 1):n, , drop = FALSE] * e[(l + 1):n], X[1:(n - l), , drop = FALSE] * e[1:(n - l)])
    S <- S + (1 - l / (L + 1)) * (G + t(G))
  }
  B <- solve(crossprod(X)); sqrt(diag(B %*% S %*% B) * n / (n - ncol(X)))
}

# ---- models ------------------------------------------------------------------
pred_all <- list(); est <- list(); gaps <- list(); diag_rows <- list(); est_cv <- list()
for (y in names(outcomes)) {
  d$ly <- log(d[[y]])
  # (1) counterfactual: fit trend + weekday on the pre-Copilot days only, project forward
  pre_fit <- lm(ly ~ t + weekday, data = filter(d, period == "Before AI tools"))
  pi <- exp(predict(pre_fit, newdata = d, interval = "prediction"))
  pred_all[[y]] <- data.frame(d[c("date", "period")], outcome = outcomes[[y]], actual = d[[y]],
                              fit = pi[, "fit"], lwr = pi[, "lwr"], upr = pi[, "upr"])
  g <- pred_all[[y]] |> filter(period != "Before AI tools") |> group_by(period) |>
    summarise(gap = mean(actual / fit - 1), share_above_band = mean(actual > upr), share_below_band = mean(actual < lwr), .groups = "drop")
  gaps[[y]] <- data.frame(outcome = outcomes[[y]], g)

  # (2) segmented regression on all days: level jump + slope change at each launch
  full <- lm(ly ~ t + weekday + copilot + t_copilot + chatgpt + t_chatgpt, data = d)
  se_nw <- nw_se(full); b <- coef(full)
  terms <- c("copilot", "t_copilot", "chatgpt", "t_chatgpt")
  est[[y]] <- data.frame(outcome = outcomes[[y]], term = terms, estimate = b[terms], se_ols = summary(full)$coef[terms, 2],
                         se_nw = se_nw[terms], lo = b[terms] - 1.96 * se_nw[terms], hi = b[terms] + 1.96 * se_nw[terms],
                         p_nw = 2 * pnorm(-abs(b[terms] / se_nw[terms])), row.names = NULL)
  # (3) sensitivity: same model plus a COVID-era level shift (Mar 2020 - Jun 2021)
  d$covid <- as.numeric(d$date >= as.Date("2020-03-01") & d$date < copilot_date)
  cv <- lm(ly ~ t + weekday + covid + copilot + t_copilot + chatgpt + t_chatgpt, data = d)
  se_cv <- nw_se(cv); terms_cv <- c("covid", terms)
  est_cv[[y]] <- data.frame(outcome = outcomes[[y]], term = terms_cv, estimate = coef(cv)[terms_cv],
                            lo = coef(cv)[terms_cv] - 1.96 * se_cv[terms_cv], hi = coef(cv)[terms_cv] + 1.96 * se_cv[terms_cv],
                            p_nw = 2 * pnorm(-abs(coef(cv)[terms_cv] / se_cv[terms_cv])), row.names = NULL)
  lb <- Box.test(resid(full), lag = 6, type = "Ljung-Box")
  diag_rows[[y]] <- data.frame(outcome = outcomes[[y]], acf_lag1 = acf(resid(full), plot = FALSE)$acf[2],
                               ljung_box_p = lb$p.value, pre_trend_pct_per_year = 100 * (exp(12 * coef(pre_fit)["t"]) - 1),
                               pre_r2 = summary(pre_fit)$r.squared)
}
pred <- bind_rows(pred_all); est <- bind_rows(est); gaps <- bind_rows(gaps); diagn <- bind_rows(diag_rows)
est <- est |> mutate(pct = 100 * (exp(estimate) - 1), pct_lo = 100 * (exp(lo) - 1), pct_hi = 100 * (exp(hi) - 1))
est_cv <- bind_rows(est_cv) |> mutate(pct = 100 * (exp(estimate) - 1), pct_lo = 100 * (exp(lo) - 1), pct_hi = 100 * (exp(hi) - 1))
write.csv(est_cv, "results/its_estimates_covid_sensitivity.csv", row.names = FALSE)
write.csv(est, "results/its_estimates.csv", row.names = FALSE)
write.csv(gaps, "results/gap_table.csv", row.names = FALSE)
write.csv(diagn, "results/diagnostics.csv", row.names = FALSE)
write.csv(d |> select(-ly), "results/daily_wide.csv", row.names = FALSE)

# ---- figures -----------------------------------------------------------------
# A: raw pushes, the "it was growing anyway" hook
pA <- ggplot(d, aes(date, pushes / 1e6)) + geom_line(colour = PRE, linewidth = 1) +
  geom_point(aes(colour = period), size = 2.5) + vlines +
  scale_colour_manual(values = c(PRE, "#E59866", POST), name = NULL) +
  labs(title = "Pushes per day on GitHub, 2019-2024", x = NULL, y = "Pushes (millions)") +
  theme(legend.position = "bottom")
save(pA, "A_pushes_raw.png")

# C: serial vs parallel time (needs timing.txt from combine.sh)
if (file.exists("timing.txt")) {
  tm <- read.table("timing.txt", sep = "|", col.names = c("job", "sec", "start", "end", "state"))
  tm <- tm[grepl("_", tm$job), ]
  serial_min <- sum(tm$sec) / 60
  wall_min <- as.numeric(difftime(max(as.POSIXct(tm$end, format = "%Y-%m-%dT%H:%M:%S")),
                                  min(as.POSIXct(tm$start, format = "%Y-%m-%dT%H:%M:%S")), units = "mins"))
  tc <- data.frame(how = factor(c("One after another\n(sum of 72 jobs)", "Slurm array\n(72 in parallel)"),
                                levels = c("One after another\n(sum of 72 jobs)", "Slurm array\n(72 in parallel)")),
                   min = c(serial_min, wall_min))
  pC <- ggplot(tc, aes(how, min / 60, fill = how)) + geom_col(width = 0.55, show.legend = FALSE) +
    geom_text(aes(label = sprintf("%.1f h", min / 60)), vjust = -0.4, size = 7) +
    scale_fill_manual(values = c(PRE, POST)) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = sprintf("Slurm made the run %.0fx faster", serial_min / wall_min), x = NULL, y = "Hours")
  save(pC, "C_speedup.png", w = 9)
  timing_line <- sprintf("Timing: %d jobs, serial %.1f h, parallel wall %.1f min, speedup %.0fx, median job %.1f min, longest %.1f min",
                         nrow(tm), serial_min / 60, wall_min, serial_min / wall_min, median(tm$sec) / 60, max(tm$sec) / 60)
} else timing_line <- "Timing: timing.txt not found"

# D: what happens in one day (latest June 15)
day_pick <- max(d$date[format(d$date, "%m") == "06"])
dd <- long |> filter(date == day_pick, grepl(":", key)) |> slice_max(count, n = 10) |>
  mutate(key = sub(":-$", "", sub("Event", "", key)), key = reorder(key, count))
pD <- ggplot(dd, aes(count / 1e3, key)) + geom_col(fill = BAND) +
  geom_text(aes(label = format(round(count / 1e3), big.mark = ",")), hjust = -0.15, size = 6) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = paste("Top 10 human event types on", format(day_pick, "%b %d, %Y")), x = "Events (thousands)", y = NULL)
save(pD, "D_event_mix.png")

# E: how much of GitHub is bots
be <- d |> mutate(`[bot] accounts (removed)` = bot_events / (bot_events + human_events),
                  `names ending in "bot" (kept)` = botlike_events / (bot_events + human_events)) |>
  select(date, `[bot] accounts (removed)`, `names ending in "bot" (kept)`) |> pivot_longer(-date)
pE <- ggplot(be, aes(date, value, colour = name)) + geom_line(linewidth = 1.2) + vlines +
  scale_y_continuous(labels = scales::percent) + scale_colour_manual(values = c(POST, BAND), name = NULL) +
  labs(title = "Share of all GitHub events made by bots", x = NULL, y = NULL) + theme(legend.position = "bottom")
save(pE, "E_bots.png")

# F: commits mentioning AI tools, per 10,000 commits
af <- d |> transmute(date, Total = ai_commits, `OpenAI / ChatGPT / GPT-4` = ai_openai, Copilot = ai_copilot,
                     Claude = ai_claude, `Codeium / Cursor` = ai_other, commits) |>
  pivot_longer(Total:`Codeium / Cursor`) |> mutate(rate = 1e4 * value / commits,
  name = factor(name, levels = c("Total", "OpenAI / ChatGPT / GPT-4", "Copilot", "Claude", "Codeium / Cursor")))
pF <- ggplot(af, aes(date, rate, colour = name, linewidth = name == "Total")) + geom_line() + vlines +
  scale_linewidth_manual(values = c(0.8, 1.8), guide = "none") +
  scale_colour_manual(values = c("black", POST, "#2E86C1", "#D68910", "#7D3C98"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
  labs(title = "Commits mentioning AI tools", x = NULL, y = "Per 10,000 commits") +
  theme(legend.position = "bottom") + guides(colour = guide_legend(nrow = 2))
save(pF, "F_ai_mentions.png")

# G: method sketch (illustrative numbers, not data)
s <- data.frame(t = 0:40); s$trend <- 100 * 1.01^s$t
s$actual <- ifelse(s$t < 25, s$trend, s$trend * 1.12) * (1 + 0.015 * sin(s$t * 1.7))
pG <- ggplot(s, aes(t)) +
  geom_line(data = subset(s, t < 25), aes(y = trend), colour = PRE, linewidth = 1.5) +
  geom_line(data = subset(s, t >= 24), aes(y = trend), colour = PRE, linewidth = 1.5, linetype = "dashed") +
  geom_point(aes(y = actual, colour = t >= 25), size = 3, show.legend = FALSE) +
  scale_colour_manual(values = c(PRE, POST)) + geom_vline(xintercept = 24.5, linetype = "dotted") +
  annotate("segment", x = 37, xend = 37, y = s$trend[38] + 1, yend = s$actual[38] - 1,
           arrow = arrow(ends = "both", length = unit(0.25, "cm")), colour = POST, linewidth = 1) +
  annotate("text", x = 36.5, y = (s$trend[38] + s$actual[38]) / 2, label = "effect", hjust = 1, size = 7, colour = POST) +
  annotate("text", x = 33, y = s$trend[34] - 14, label = "trend projected\nfrom before launch", size = 6, colour = PRE) +
  annotate("text", x = 24.5, y = Inf, label = "launch", vjust = 1.5, hjust = -0.1, size = 6) +
  labs(title = "Interrupted time series: compare actual with the projected trend", x = "Time", y = "log(events)") +
  theme(axis.text = element_blank())
save(pG, "G_method.png")

# H: the main result, actual vs pre-AI projection with 95% prediction band
pH <- ggplot(pred, aes(date)) +
  geom_ribbon(aes(ymin = lwr / 1e3, ymax = upr / 1e3), fill = BAND, alpha = 0.25) +
  geom_line(aes(y = fit / 1e3), colour = BAND, linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = actual / 1e3, colour = period != "Before AI tools"), size = 2.2, show.legend = FALSE) +
  scale_colour_manual(values = c(PRE, POST)) +
  geom_vline(data = launches, aes(xintercept = date), linetype = "dotted", colour = POST) +
  facet_wrap(~ factor(outcome, levels = outcomes), scales = "free_y", ncol = 3) +
  labs(title = "Actual activity (dots) vs trend from before Copilot (band)", x = NULL, y = "Per day (thousands)") +
  theme(strip.text = element_text(face = "bold"), axis.text.x = element_text(size = 13))
save(pH, "H_actual_vs_predicted.png", w = 15)

# I: estimated level jumps with Newey-West 95% CIs
ei <- bind_rows(mutate(est, model = "Trend + weekday"),
                mutate(est_cv, model = "+ COVID-era shift")) |>
  filter(term %in% c("copilot", "chatgpt")) |>
  mutate(launch = factor(ifelse(term == "copilot", "Copilot (Jun 2021)", "ChatGPT (Nov 2022)"),
                         levels = c("Copilot (Jun 2021)", "ChatGPT (Nov 2022)")),
         model = factor(model, levels = c("Trend + weekday", "+ COVID-era shift")),
         outcome = factor(outcome, levels = rev(outcomes)))
pI <- ggplot(ei, aes(pct, outcome, colour = launch)) + geom_vline(xintercept = 0, colour = "grey30") +
  geom_errorbar(aes(xmin = pct_lo, xmax = pct_hi), width = 0.3, orientation = "y", linewidth = 1.2,
                position = position_dodge(0.55)) +
  geom_point(size = 4, position = position_dodge(0.55)) + facet_wrap(~ model) +
  scale_colour_manual(values = c(POST, "#2E86C1"), name = NULL) +
  labs(title = "Jump at each launch, with Newey-West 95% CI", x = "Change in level (%)", y = NULL) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold"))
save(pI, "I_jumps.png", w = 14)

# backup: the under-recorded day, hour by hour, next to its neighbours
if (file.exists("data/hourly.csv")) {
  hq <- read.csv("data/hourly.csv") |> filter(date %in% c("2021-09-15", "2021-10-15", "2021-11-15"))
  pQ <- ggplot(hq, aes(hour, human_events / 1e3, colour = date == "2021-10-15", group = date)) +
    geom_line(linewidth = 1.3) + geom_point(size = 2) +
    scale_colour_manual(values = c(PRE, POST), guide = "none") +
    annotate("text", x = 12, y = 60, label = "Oct 15, 2021: flat, ~1/3 of normal -> excluded", colour = POST, size = 6) +
    annotate("text", x = 12, y = 165, label = "Sep 15 and Nov 15, 2021", colour = PRE, size = 6) +
    labs(title = "One day was only partly recorded by GH Archive", x = "Hour (UTC)", y = "Human events (thousands)")
  save(pQ, "Q_capture_gap.png")
}

# backup: residual autocorrelation of the segmented model for pushes
d$ly <- log(d$pushes)
r <- resid(lm(ly ~ t + weekday + copilot + t_copilot + chatgpt + t_chatgpt, data = d))
ac <- acf(r, lag.max = 12, plot = FALSE)
pR <- ggplot(data.frame(lag = ac$lag[-1], acf = ac$acf[-1]), aes(lag, acf)) + geom_col(fill = BAND, width = 0.5) +
  geom_hline(yintercept = c(-1, 1) * 1.96 / sqrt(length(r)), linetype = "dashed", colour = POST) +
  labs(title = "Residual autocorrelation (pushes model)", x = "Lag (months)", y = "ACF")
save(pR, "R_residual_acf.png", w = 9)

# ---- summary numbers for slides and report ------------------------------------
yr <- function(v, y) mean(v[format(d$date, "%Y") == y])
sink("results/summary.txt")
cat("Days analysed:", nrow(d), " (dropped for <20 hours:", length(dropped), ")\n")
cat(timing_line, "\n")
cat(sprintf("Pushes/day: %.2fM in 2019 -> %.2fM in 2024\n", yr(d$pushes, "2019") / 1e6, yr(d$pushes, "2024") / 1e6))
cat(sprintf("Bot share of all events: %.0f%% in 2019 -> %.0f%% in 2024\n",
            100 * yr(d$bot_events / (d$bot_events + d$human_events), "2019"), 100 * yr(d$bot_events / (d$bot_events + d$human_events), "2024")))
cat(sprintf("AI-mention commits per 10,000: %.1f in 2019 -> %.1f in 2024\n",
            yr(1e4 * d$ai_commits / d$commits, "2019"), yr(1e4 * d$ai_commits / d$commits, "2024")))
cat("\nGap between actual and pre-AI trend (mean of actual/predicted - 1):\n")
print(gaps |> mutate(gap = pct(gap), share_above_band = sprintf("%.0f%%", 100 * share_above_band),
                     share_below_band = sprintf("%.0f%%", 100 * share_below_band)), row.names = FALSE)
cat("\nSegmented model, Newey-West 95% CI (level jumps in %, slopes in % per month):\n")
print(est |> transmute(outcome, term, pct = round(pct, 1), ci = sprintf("[%.1f, %.1f]", pct_lo, pct_hi), p_nw = signif(p_nw, 2)), row.names = FALSE)
cat("\nSensitivity, adding a COVID-era level shift (Mar 2020 - Jun 2021):\n")
print(est_cv |> transmute(outcome, term, pct = round(pct, 1), ci = sprintf("[%.1f, %.1f]", pct_lo, pct_hi), p_nw = signif(p_nw, 2)), row.names = FALSE)
cat("\nExcluded (under-recorded):", format(bad_capture), "\n")
cat("\nDiagnostics:\n"); print(diagn |> mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)
sink()
cat(readLines("results/summary.txt"), sep = "\n")
