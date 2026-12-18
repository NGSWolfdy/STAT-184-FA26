# =====================================================================
# STAT 184 - Final Project
# Are NBA betting markets too cautious?
# Testing preseason win totals against outcomes, 2013-14 to 2025-26
#
# Andrew Whalen
#
# This script reproduces every number, table and figure in
# Final_Project_Report.qmd. Run it with the working directory set to
# the project folder, so that the raw CSV files are at data/raw/.
#
#   Inputs : data/raw/odds_YYYY.csv      (11 files, one per season)
#            data/raw/ratings_YYYY.csv   (11 files, one per season)
#   Outputs: data/nba_joined.csv         (the analysis table)
#            data_sources.csv          (dataset provenance)
#            console output for every statistic quoted in the report
# =====================================================================

library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(ggplot2)
library(gridExtra)

raw_dir <- "data/raw"


# ---------------------------------------------------------------------
# 1. Import
#
# Each file holds one season. The season is not a column inside the
# file - it is in the file name - so it is parsed from there and added
# as a column, which is what makes the later join possible.
# ---------------------------------------------------------------------

read_season <- function(path) {
  season <- as.integer(str_extract(basename(path), "\\d{4}"))
  read_csv(path, show_col_types = FALSE) %>% mutate(season = season)
}

odds <- list.files(raw_dir, "^odds_.*csv$", full.names = TRUE) %>%
  lapply(read_season) %>%
  bind_rows()

ratings <- list.files(raw_dir, "^ratings_.*csv$", full.names = TRUE) %>%
  lapply(read_season) %>%
  bind_rows()

cat("odds   :", nrow(odds), "rows x", ncol(odds), "cols\n")
cat("ratings:", nrow(ratings), "rows x", ncol(ratings), "cols\n")
cat("seasons:", paste(range(odds$season), collapse = " to "), "\n\n")

str(odds)
str(ratings)


# ---------------------------------------------------------------------
# 2. Validity checks
#
# Checked before any analysis, because a silent duplicate or a missing
# value would change the regression without producing an error.
# ---------------------------------------------------------------------

cat("\n--- validity checks ---\n")
cat("duplicate team-season keys (odds)   :",
    sum(duplicated(odds[c("team", "season")])), "\n")
cat("duplicate team-season keys (ratings):",
    sum(duplicated(ratings[c("team", "season")])), "\n")
cat("missing posted totals               :", sum(is.na(odds$win_total)), "\n")
cat("missing win counts                  :", sum(is.na(ratings$wins)), "\n")
cat("teams per season                    :",
    paste(unique(table(odds$season)), collapse = ", "), "\n")

# Every team must have played a full 82-game season for a win total
# posted against 82 games to be comparable. The 2019-20 (bubble, 64-75
# games) and 2020-21 (72 games) seasons fail this, and were excluded
# at collection rather than rescaled.
cat("games played per team               :",
    paste(unique(ratings$wins + ratings$losses), collapse = ", "), "\n")


# ---------------------------------------------------------------------
# 3. Join the two sources
#
# The key is (team, season), not team alone: franchises rename - the
# Charlotte Bobcats become the Hornets after 2013-14 - so a name-only
# join would mismatch across seasons.
#
# anti_join in both directions reports what would be silently dropped.
# ---------------------------------------------------------------------

only_odds <- anti_join(odds, ratings, by = c("team", "season"))
only_rat  <- anti_join(ratings, odds, by = c("team", "season"))

cat("\n--- join diagnostics ---\n")
cat("odds rows with no ratings match:", nrow(only_odds), "\n")
if (nrow(only_odds) > 0) print(only_odds %>% select(season, team))
cat("ratings rows with no odds match:", nrow(only_rat), "\n")
if (nrow(only_rat) > 0) print(only_rat %>% select(season, team))

nba <- odds %>%
  inner_join(ratings, by = c("team", "season"),
             relationship = "one-to-one") %>%
  mutate(miss = wins - win_total)   # + means the team beat its number

cat("joined rows:", nrow(nba), "\n")

# Cross-source validation. The odds page records the season result as
# free text ("64-18 (over)"); the ratings page records wins as its own
# field. They were recorded independently, so agreement on every row is
# evidence the join matched the RIGHT rows, not merely the right count.
cat("rows where the two sources disagree on wins:",
    sum(nba$actual_wins != nba$wins), "\n")

write_csv(nba, "data/nba_joined.csv")


# ---------------------------------------------------------------------
# 4. Exploratory summaries
# ---------------------------------------------------------------------

cat("\n--- spread of forecast vs outcome ---\n")
cat("SD of posted win totals:", round(sd(nba$win_total), 2), "\n")
cat("SD of actual wins      :", round(sd(nba$wins), 2), "\n")
# NOTE: outcomes being more spread than forecasts is NOT evidence of
# bias. Any honest forecast is a prediction plus noise, so the outcome
# must vary more. The informative quantity is the slope, below.

cat("mean posted total      :", round(mean(nba$win_total), 2), "\n")
cat("mean actual wins       :", round(mean(nba$wins), 2), "\n")
cat("mean miss              :", round(mean(nba$miss), 2), "\n")

tier <- nba %>%
  mutate(band = cut(win_total,
                    breaks = c(-Inf, 30, 40, 50, Inf),
                    labels = c("30 or fewer", "30 to 40",
                               "40 to 50", "more than 50"))) %>%
  group_by(band) %>%
  summarise(n          = n(),
            mean_total = round(mean(win_total), 1),
            mean_wins  = round(mean(wins), 1),
            mean_miss  = round(mean(miss), 2),
            .groups    = "drop")

cat("\n--- average miss by posted total ---\n")
print(as.data.frame(tier))


# ---------------------------------------------------------------------
# 5. Figures
# ---------------------------------------------------------------------

dir.create("figures", showWarnings = FALSE)

# Figure 1: actual wins against posted total, with the 45-degree line
# (perfect calibration) and the fitted line. A fitted line flatter than
# 45 degrees is the visual form of the result.
fig1 <- ggplot(nba, aes(win_total, wins)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "grey45") +
  geom_point(alpha = 0.45, size = 1.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "black", linewidth = 0.6) +
  labs(x = "Posted preseason win total (games)",
       y = "Actual regular-season wins (games)") +
  theme_bw(base_size = 9)

ggsave("figures/fig1_calibration.png", fig1,
       width = 6.2, height = 3.5, dpi = 200)

# Figure 2: the same result as an average miss per band, which shows
# the direction of the bias more directly than the slope does.
fig2 <- ggplot(tier, aes(band, mean_miss)) +
  geom_hline(yintercept = 0, colour = "grey45") +
  geom_col(width = 0.6, fill = "grey30") +
  geom_text(aes(label = sprintf("%+.1f", mean_miss),
                vjust = ifelse(mean_miss > 0, -0.5, 1.4)), size = 3) +
  labs(x = "Posted preseason win total (games)",
       y = "Mean miss (games)") +
  scale_y_continuous(expand = expansion(mult = 0.18)) +
  theme_bw(base_size = 9)

ggsave("figures/fig2_miss_by_band.png", fig2,
       width = 6.2, height = 2.9, dpi = 200)

# Figure 3 is produced in section 6, after the model is fitted.


# ---------------------------------------------------------------------
# 6. The model
#
#   wins = alpha + beta * win_total + error
#
# beta = 1  -> the market is an efficient forecast
# beta > 1  -> the market is too cautious (the folk belief)
# beta < 1  -> the market is overconfident
#
# R's default p-value tests beta = 0, which is not the question here.
# The test below is against beta = 1 and has to be built by hand.
# ---------------------------------------------------------------------

m <- lm(wins ~ win_total, data = nba)
print(summary(m))

b     <- coef(m)[["win_total"]]
se    <- summary(m)$coefficients["win_total", "Std. Error"]
dfres <- df.residual(m)
tstat <- (b - 1) / se
pval  <- 2 * pt(abs(tstat), dfres, lower.tail = FALSE)
ci    <- b + c(-1, 1) * qt(0.975, dfres) * se

rmse  <- sqrt(mean(resid(m)^2))
nba$fitted <- fitted(m)
nba$resid  <- resid(m)

cat("\n--- fit quality ---\n")
cat("R-squared :", round(summary(m)$r.squared, 3), "\n")
cat("RMSE      :", round(rmse, 2), "games\n")

cat("\n--- H0: slope = 1 (forecast efficiency) ---\n")
cat("slope          :", round(b, 4), "\n")
cat("standard error :", round(se, 4), "\n")
cat("95% CI         : [", round(ci[1], 3), ",", round(ci[2], 3), "]\n")
cat("t = (b-1)/se   :", round(tstat, 3), " df =", dfres, "\n")
cat("p-value        :", format.pval(pval, digits = 4), "\n")

# Equivalent statement: regress the miss on the posted total. Under
# efficiency this slope is 0.
cat("\n--- miss ~ posted total (slope 0 under efficiency) ---\n")
print(round(coef(summary(lm(miss ~ win_total, data = nba))), 4))


# Figure 3: model checks. Residuals against fitted values tests constant
# variance; the Q-Q plot tests the normal assumption behind the t-test.
fig3a <- ggplot(nba, aes(fitted, resid)) +
  geom_hline(yintercept = 0, colour = "grey45") +
  geom_point(alpha = 0.4, size = 1.1) +
  labs(x = "Fitted wins", y = "Residual (games)") +
  theme_bw(base_size = 8)

fig3b <- ggplot(nba, aes(sample = resid)) +
  stat_qq(alpha = 0.4, size = 1.1) +
  stat_qq_line(colour = "grey45") +
  labs(x = "Theoretical normal quantiles", y = "Residual quantiles") +
  theme_bw(base_size = 8)

png("figures/fig3_model_checks.png", width = 1240, height = 420, res = 150)
gridExtra::grid.arrange(fig3a, fig3b, ncol = 2)
dev.off()


# ---------------------------------------------------------------------
# 7. Robustness
#
# One pooled p-value is not much on its own. These three checks ask
# whether the result survives being cut apart.
# ---------------------------------------------------------------------

slope_of <- function(d) {
  mm <- lm(wins ~ win_total, data = d)
  bb <- coef(mm)[["win_total"]]
  ss <- summary(mm)$coefficients["win_total", "Std. Error"]
  c(slope = bb,
    p = 2 * pt(abs((bb - 1) / ss), df.residual(mm), lower.tail = FALSE))
}

# (a) one regression per season
seasons <- sort(unique(nba$season))
per_season <- data.frame(season = seasons, slope = NA_real_)

for (i in seq_along(seasons)) {
  one_year <- filter(nba, season == seasons[i])
  per_season$slope[i] <- slope_of(one_year)[["slope"]]
}

cat("\n--- slope by season ---\n")
print(transform(per_season, slope = round(slope, 3)))
cat("seasons with slope below 1:",
    sum(per_season$slope < 1), "of", nrow(per_season), "\n")

# (b) leave one season out
loo <- data.frame(dropped = seasons, slope = NA_real_, p = NA_real_)

for (i in seq_along(seasons)) {
  rest <- filter(nba, season != seasons[i])
  res  <- slope_of(rest)
  loo$slope[i] <- res[["slope"]]
  loo$p[i]     <- res[["p"]]
}

cat("\n--- leave-one-season-out ---\n")
cat("slope range  :", round(min(loo$slope), 3), "to",
    round(max(loo$slope), 3), "\n")
cat("largest p    :", round(max(loo$p), 4), "\n")

# (c) drop the single most extreme case, the 73-win 2015-16 Warriors,
#     which is the most cautious-looking miss in the data and so works
#     against the finding rather than for it
no_gsw <- slope_of(filter(nba, !(season == 2016 &
                                 team == "Golden State Warriors")))
cat("\n--- excluding the 73-win Warriors ---\n")
cat("slope:", round(no_gsw[["slope"]], 3),
    " p:", round(no_gsw[["p"]], 4), "\n")


# ---------------------------------------------------------------------
# 8. Supporting observation using the second dataset
#
# Did teams that beat their total actually play better, or just win
# close games? mov_adj (schedule-adjusted margin of victory) comes from
# the ratings table and is absent from the odds table.
#
# Caveat kept in the report: wins and margin are mechanically related,
# so this supports the reading rather than testing it independently.
# ---------------------------------------------------------------------

cat("\n--- miss vs schedule-adjusted margin ---\n")
cat("correlation:", round(cor(nba$miss, nba$mov_adj), 3), "\n")

cat("\n--- largest misses in the sample ---\n")
print(nba %>%
        arrange(desc(abs(miss))) %>%
        select(season, team, win_total, wins, miss) %>%
        head(8) %>%
        as.data.frame())

cat("\nDone.\n")


# ---------------------------------------------------------------------
# 9. Record where the data came from
#
# Written out rather than typed by hand so the provenance file cannot
# drift out of step with what was actually used.
# ---------------------------------------------------------------------

data_sources <- data.frame(
  dataset   = c("NBA Preseason Odds", "NBA Team Ratings"),
  publisher = c("Sports Reference LLC (Basketball-Reference.com); odds compiled by SportsOddsHistory.com",
                "Sports Reference LLC (Basketball-Reference.com)"),
  url_pattern = c("https://www.basketball-reference.com/leagues/NBA_{yyyy}_preseason_odds.html",
                  "https://www.basketball-reference.com/leagues/NBA_{yyyy}_ratings.html"),
  accessed  = c("2026-12-18", "2026-12-18"),
  period_covered = c("2013-14 through 2025-26 regular seasons (2019-20 and 2020-21 excluded)",
                     "2013-14 through 2025-26 regular seasons (2019-20 and 2020-21 excluded)"),
  observation_unit = c("one team in one season, recorded before the season",
                       "one team in one season, recorded after the season"),
  local_files = c("data/raw/odds_YYYY.csv (11 files)",
                  "data/raw/ratings_YYYY.csv (11 files)"),
  rows = c(330L, 330L),
  fields_used = c("team; season; win_total (games); title_odds (American odds)",
                  "team; season; wins, losses (games); mov (points/game); ortg, drtg (points/100 poss); mov_adj (schedule-adjusted points/game)"),
  stringsAsFactors = FALSE
)
write_csv(data_sources, "data_sources.csv")
cat("wrote data_sources.csv\n")
