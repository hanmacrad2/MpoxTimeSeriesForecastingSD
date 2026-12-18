library(ggplot2)
library(dplyr)
library(tidyr)

# =============================================================================
# Cross-correlation screening of predictor jurisdictions for San Diego County
#
# Purpose
#   For each candidate jurisdiction, find the lag (1-25 weeks) at which its
#   weekly Mpox case counts are most strongly correlated with San Diego County
#   (SDC) cases, and flag jurisdictions whose peak correlation is >= 0.40.
#   Jurisdictions that pass are the screened predictors used in the VAR-Lasso.
#
# How the candidate list was built (two stages)
#   Stage 1 - Candidate pool: the 20 jurisdictions with the most Mpox cases in
#             2022 + 2023 combined (weekly CDC data, summed over both years).
#   Stage 2 - Correlation screen: of those 20, keep jurisdictions with at least
#             one lag (1-25 weeks) where r with SDC >= 0.40, using 2023 data only.
#   The survivors are list_jur (the predictors passed to the VAR-Lasso).
#
# Stage 1 result: top 20 jurisdictions by total Mpox cases, 2022 + 2023
#   (weekly CDC data; the underlying data are not posted on GitHub)
#
#   Rank  Jurisdiction          2022   2023   Total   Screen (peak r >= 0.40, 2023)
#   ----  --------------------  -----  -----  ------  -----------------------------
#      1  NewYorkCity            3837    198    4035   passed
#      2  California             2966    251    3217   not passed
#      3  Texas                  2969    187    3156   not passed
#      4  Florida                2858    109    2967   not passed
#      5  LA                     2281    120    2401   passed
#      6  Georgia                1986     90    2076   passed
#      7  Illinois               1424    145    1569   passed
#      8  NewJersey               764     37     801   passed
#      9  Maryland                740     24     764   not passed
#     10  Washington              653     81     734   not passed
#     11  NorthCarolina           703     12     715   not passed
#     12  Arizona                 584     18     602   not passed
#     13  Virginia                566     11     577   not passed
#     14  Philadelphia            552      9     561   passed
#     15  DistrictofColumbia      525     32     557   not passed
#     16  SanDiego                471     59     530   (target / outcome)
#     17  Massachusetts           454     24     478   passed
#     18  Ohio                    393     28     421   passed
#     19  NewYork                 375     43     418   passed
#     20  Colorado                402     15     417   passed
#
# Stage 2 result: SanDiego is the outcome, so it is excluded from the predictor
#   candidates (19 candidates). 10 of the 19 had at least one lag (1-25 weeks)
#   with r >= 0.40 and form list_jur:
#     NewYorkCity, LA, Illinois, Colorado, Philadelphia, Ohio, Georgia,
#     NewJersey, NewYork, Massachusetts
#   The other 9 never reached r >= 0.40 and were dropped:
#     California, Texas, Florida, Maryland, Washington, NorthCarolina,
#     Arizona, Virginia, DistrictofColumbia
#   (Run this script to reproduce the peak r and lag for each; see
#   Table_top20_screening.csv.)
#
# Method
#   For each jurisdiction j and lag k, the Pearson correlation is computed
#   between SDC at week t and jurisdiction j at week t - k, so a positive lag
#   means jurisdiction j leads SDC. The peak is the lag with the highest
#   correlation (lags 1-25, raw weekly counts).
#
# Data
#   Stage 1 uses 2022 + 2023 totals (ranking only). Stage 2 uses 2023 TRAINING
#   data only (no 2024 data). Requires data_mpox with columns:
#   Jurisdiction, Cases (raw weekly count), date_week_start, Year.
#   (Weekly CDC data are not posted on GitHub; load locally as below.)
#
# Outputs
#   top20 : the 20 jurisdictions by total 2022+2023 cases
#   peaks : peak correlation, its lag, and whether it is >= 0.40, per jurisdiction
#   fig2  : lagged correlation by jurisdiction, with the 0.40 threshold marked
#           (saved as Figure2_lagged_correlations.png)
#
# Used for
#   Predictor selection (Methods, Section 4.4) and the correlation figure
#   (Section 2.1).
# =============================================================================

# ---- Load data (local only) --------------------------------------------------
# DATA_FOLDER and file_name must be defined locally
#data_mpox <- readxl::read_excel(path = paste0(DATA_FOLDER, file_name))

THRESH  <- 0.40
MAX_LAG <- 25
TARGET  <- "SanDiego"
N_TOP   <- 20

# Rows that are aggregates, not jurisdictions (edit if your file has others).
# Check the printed ranking below and add any national/total rows here.
EXCLUDE <- c("US", "USA", "UnitedStates", "Total", "National")

# ---- 0. Stage 1: top 20 by total cases, 2022 + 2023 --------------------------
# Must use data_mpox (NOT data_year, which is filtered to Year >= 2023)
totals_2223 <- data_mpox %>%
  filter(Year %in% c(2022, 2023), !Jurisdiction %in% EXCLUDE) %>%
  group_by(Jurisdiction) %>%
  summarise(cases_2022 = sum(Cases[Year == 2022], na.rm = TRUE),
            cases_2023 = sum(Cases[Year == 2023], na.rm = TRUE),
            total_2022_2023 = sum(Cases, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(total_2022_2023)) %>%
  mutate(rank = row_number())

top20 <- totals_2223 %>% slice_head(n = N_TOP)
print(top20, n = Inf)

# Published top 20 (as listed in the header), in rank order
top20_published <- c("NewYorkCity", "California", "Texas", "Florida", "LA",
                     "Georgia", "Illinois", "NewJersey", "Maryland", "Washington",
                     "NorthCarolina", "Arizona", "Virginia", "Philadelphia",
                     "DistrictofColumbia", "SanDiego", "Massachusetts", "Ohio",
                     "NewYork", "Colorado")
cat("Recomputed top 20 matches header (same set)?  ",
    setequal(top20$Jurisdiction, top20_published), "\n")
cat("Recomputed top 20 matches header (same order)? ",
    identical(top20$Jurisdiction, top20_published), "\n")

if (TARGET %in% top20$Jurisdiction) {
  message("Note: ", TARGET, " is in the top ", N_TOP,
          "; it is the outcome, so it is dropped from the predictor candidates.")
}
candidates <- setdiff(top20$Jurisdiction, TARGET)

# Ready-to-paste comment block for the file header
top20_comment <- c(
  paste0("#   Top ", N_TOP, " jurisdictions by total cases, 2022 + 2023 (rank: cases):"),
  paste0("#     ", top20$rank, ". ", top20$Jurisdiction,
         " (", format(top20$total_2022_2023, big.mark = ","), ")")
)
cat("\n----- paste into header -----\n",
    paste(top20_comment, collapse = "\n"), "\n-----------------------------\n", sep = "")

# ---- Stage 2 data: 2023 only --------------------------------------------------
data_2023 <- data_mpox %>% filter(Year == 2023)

pretty_names_all <- c(
  NewYorkCity = "New York City", LA = "Los Angeles County",
  Illinois = "Illinois", Colorado = "Colorado", Philadelphia = "Philadelphia",
  Ohio = "Ohio", Georgia = "Georgia", NewJersey = "New Jersey",
  NewYork = "New York (state)", Massachusetts = "Massachusetts"
)
# Fallback: any jurisdiction without a pretty name uses its raw name
pretty_names <- setNames(
  ifelse(candidates %in% names(pretty_names_all),
         pretty_names_all[candidates], candidates),
  candidates)

# ---- 1. Wide format: one column per jurisdiction ---------------------------
cases_wide <- data_2023 %>%
  filter(Jurisdiction %in% c(TARGET, candidates)) %>%
  select(date_week_start, Jurisdiction, Cases) %>%
  pivot_wider(names_from = Jurisdiction, values_from = Cases) %>%
  arrange(date_week_start)

absent <- setdiff(c(TARGET, candidates), names(cases_wide))
if (length(absent) > 0) {
  warning("Not found in 2023 data (check spelling): ", paste(absent, collapse = ", "))
  candidates <- intersect(candidates, names(cases_wide))
}
cat("Weeks:", nrow(cases_wide), "|",
    as.character(min(cases_wide$date_week_start)), "to",
    as.character(max(cases_wide$date_week_start)), "\n")

# ---- 2. Lagged correlation function ------------------------------------------
# San Diego at week t vs jurisdiction at week t - lag
# (positive lag = the other jurisdiction LEADS San Diego)
lagged_cor <- function(x, y, lag) {
  n     <- length(x)
  x_lag <- x[(lag + 1):n]
  y_lag <- y[1:(n - lag)]
  ok    <- complete.cases(x_lag, y_lag)
  if (sum(ok) >= 3 && sd(x_lag[ok]) > 0 && sd(y_lag[ok]) > 0)
    cor(x_lag[ok], y_lag[ok]) else NA_real_
}

sd_series <- cases_wide[[TARGET]]

ccf_sd <- expand.grid(jurisdiction = candidates, lag = 1:MAX_LAG,
                      stringsAsFactors = FALSE) %>%
  rowwise() %>%
  mutate(correlation = lagged_cor(sd_series, cases_wide[[jurisdiction]], lag)) %>%
  ungroup()

# ---- 3. Peak correlation per jurisdiction ------------------------------------
peaks <- ccf_sd %>%
  group_by(jurisdiction) %>%
  slice_max(correlation, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(desc(correlation)) %>%
  mutate(meets_threshold = correlation >= THRESH)

print(peaks, n = Inf)   # peak r and the lag at which it occurs

# ---- 3b. Stage 2 result: screened predictors (list_jur) ---------------------
list_jur_screened <- peaks %>% filter(meets_threshold) %>% pull(jurisdiction)

list_jur_published <- c("NewYorkCity", "LA", "Illinois", "Colorado", "Philadelphia",
                        "Ohio", "Georgia", "NewJersey", "NewYork", "Massachusetts")

cat("\nScreened list_jur (", length(list_jur_screened), "):\n  ",
    paste(list_jur_screened, collapse = ", "), "\n", sep = "")
cat("Dropped (peak r < ", THRESH, "): ",
    paste(setdiff(candidates, list_jur_screened), collapse = ", "), "\n", sep = "")
cat("Matches published list_jur? ",
    setequal(list_jur_screened, list_jur_published), "\n")
cat("  In screen but not published: ",
    paste(setdiff(list_jur_screened, list_jur_published), collapse = ", "), "\n")
cat("  Published but not in screen: ",
    paste(setdiff(list_jur_published, list_jur_screened), collapse = ", "), "\n")

# Table to cite: top 20 with peak r, lag, and pass/fail
screen_table <- top20 %>%
  left_join(peaks, by = c("Jurisdiction" = "jurisdiction")) %>%
  select(rank, Jurisdiction, total_2022_2023,
         peak_r = correlation, peak_lag = lag, meets_threshold)
print(screen_table, n = Inf)
write.csv(screen_table, "Table_top20_screening.csv", row.names = FALSE)

# ---- 4. One plot: all jurisdictions, coloured lines --------------------------
ccf_sd <- ccf_sd %>%
  mutate(label = factor(pretty_names[jurisdiction],
                        levels = pretty_names[peaks$jurisdiction]))  # legend: strongest first

fig2 <- ggplot(ccf_sd, aes(x = lag, y = correlation, colour = label)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_hline(yintercept = THRESH, linetype = "dashed",
             colour = "black", linewidth = 0.6) +
  annotate("text", x = MAX_LAG, y = THRESH, label = paste0("r = ", THRESH),
           hjust = 1, vjust = -0.6, size = 3.2) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = scales::hue_pal()(length(unique(ccf_sd$label))),
                      name = "Jurisdiction") +
  scale_x_continuous(breaks = seq(1, MAX_LAG, 2)) +
  scale_y_continuous(breaks = seq(-1, 1, 0.2)) +
  labs(
    x = "Lag (weeks): other jurisdiction leads San Diego County",
    y = "Correlation (r)",
    title = "Lagged correlations between San Diego County and other jurisdictions",
    subtitle = "Weekly case counts, 2023; dashed line marks r = 0.40"
  ) +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"))

print(fig2)
ggsave("Figure2_lagged_correlations.png", fig2,
       width = 10, height = 6, dpi = 300, bg = "white")