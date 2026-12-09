# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom", "ggrepel", "maps"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggrepel)
library(maps)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# STEP 1: LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Focus area: Career Earnings & Pay Gaps + Geographic Divide.
#   - OEWS national / MSA / state: entry (a_pct10), typical (a_median) and senior
#     (a_pct90) pay, pay skew and the p90/p10 pay gap
#   - QCEW county: industry concentration (retail, healthcare, info shares) and
#     the Task 3 weighted vs. unweighted comparison
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# --- STEP 1a: Load CSVs from data/ -------------------------------------------
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE, progress = FALSE
)
oews_cols  <- cols(area = col_character(), occ_code = col_character(), .default = col_guess())
oews_nat   <- read_csv("data/bls_oews_national.csv", col_types = oews_cols, show_col_types = FALSE, progress = FALSE)
oews_msa   <- read_csv("data/bls_oews_msa.csv",      col_types = oews_cols, show_col_types = FALSE, progress = FALSE)
oews_state <- read_csv("data/bls_oews_state.csv",    col_types = oews_cols, show_col_types = FALSE, progress = FALSE)
# --- END STEP 1a -------------------------------------------------------------

# --- STEP 1b: Clean, Audit & Engineer Features --------------------------------
# BLS May 2024 OEWS top code: wages >= $239,200/yr ($115/hr) are published as blank.
top_code_annual <- 239200
pcts <- c("a_pct10", "a_pct25", "a_median", "a_pct75", "a_pct90")

# QCEW: keep real counties only
qcew <- qcew_raw |>
  filter(!str_ends(area_fips, "000"),          # state / US totals
         !str_ends(area_fips, "999"),          # "unknown county" statewide rows
         str_sub(area_fips, 1, 2) <= "56") |>  # territories (PR, VI)
  mutate(industry_clean    = str_replace_all(industry_label, "_", " "),
         workers_per_estab = if_else(annual_avg_estabs > 0, annual_avg_emplvl / annual_avg_estabs, NA_real_))

# OEWS national: ONE o_group level (detailed). Top-coded percentiles are filled at
# the cap and flagged instead of dropped, so high earners stay in the data.
oews_nat_clean <- oews_nat |>
  filter(o_group == "detailed", tot_emp >= 100) |>
  mutate(
    hourly_only      = hourly %in% TRUE,                 # no annual wage published
    top_coded        = !hourly_only & is.na(a_pct90),    # p90 capped -> spread is a lower bound
    top_coded_median = !hourly_only & is.na(a_median),   # median capped (mostly physicians)
    across(all_of(pcts), ~ if_else(!hourly_only & is.na(.x), top_code_annual, .x)),
    spread_ratio = a_pct90 / a_pct10,
    dollar_gap   = a_pct90 - a_pct10,
    pay_skew     = a_mean / a_median
  )

# OEWS MSA: detailed occupations with a published median and >= 30 workers
oews_msa_clean <- oews_msa |>
  filter(o_group == "detailed", tot_emp >= 30, a_median > 0) |>
  inner_join(oews_nat_clean |> select(occ_code, nat_median = a_median, top_coded_median),
             by = join_by(occ_code)) |>
  mutate(pay_skew          = a_mean / a_median,
         metro_pay_premium = if_else(top_coded_median, NA_real_, a_median / nat_median - 1))

# Occupations with their major group (first 2 digits of the SOC code)
major_titles <- oews_nat |>
  filter(o_group == "major") |>
  transmute(major = str_sub(occ_code, 1, 2),
            major_title = str_remove(occ_title, " Occupations$"))

occ_groups <- oews_nat_clean |>
  filter(!hourly_only) |>
  mutate(major = str_sub(occ_code, 1, 2)) |>
  left_join(major_titles, by = "major")

group_skew <- occ_groups |>
  group_by(major_title) |>
  summarise(n_occ      = n(),
            workers_m  = sum(tot_emp) / 1e6,
            pay_skew   = weighted.mean(pay_skew, tot_emp),
            spread     = weighted.mean(spread_ratio, tot_emp),
            dollar_gap = weighted.mean(dollar_gap, tot_emp),
            top_coded  = sum(top_coded),
            .groups = "drop") |>
  arrange(desc(pay_skew))

# Metro level: one "All Occupations" row per metro + Census region
msa_region <- oews_msa |>
  filter(o_group == "total") |>
  inner_join(state_lookup, by = c("prim_state" = "state_abbr")) |>   # drops Puerto Rico (no region)
  select(area, area_title, prim_state, region, a_pct10, a_median, a_pct90) |>
  mutate(spread = a_pct90 / a_pct10)

msa_skew <- oews_msa_clean |>
  filter(!is.na(a_mean), !is.na(tot_emp)) |>
  group_by(area) |>
  summarise(n_occ = n(), metro_skew = weighted.mean(pay_skew, tot_emp), .groups = "drop") |>
  inner_join(msa_region, by = "area")

# State level: industry employment shares from QCEW counties summed to states
# (industry rows = private ownership; Total = all ownerships incl. government)
state_industry <- qcew |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  group_by(state_fips, industry_label) |>
  summarise(emp = sum(annual_avg_emplvl), n_cty = n(), .groups = "drop") |>
  pivot_wider(names_from = industry_label, values_from = c(emp, n_cty)) |>
  transmute(state_fips,
            share_retail    = emp_Retail_Trade / emp_Total_All_Industries,
            share_health    = emp_Healthcare_Social_Assistance / emp_Total_All_Industries,
            share_info      = emp_Information_Tech_Media / emp_Total_All_Industries,
            health_coverage = n_cty_Healthcare_Social_Assistance / n_cty_Total_All_Industries)

state_df <- oews_state |>
  filter(o_group == "total", area_type == 2) |>                        # 50 states + DC
  inner_join(state_lookup, by = c("prim_state" = "state_abbr")) |>
  inner_join(state_industry, by = "state_fips") |>
  mutate(spread     = a_pct90 / a_pct10,
         log_spread = log(spread),
         dollar_gap = a_pct90 - a_pct10) |>
  select(state_abbr = prim_state, area_title, region, a_pct10, a_median, a_pct90,
         spread, log_spread, dollar_gap, starts_with("share_"), health_coverage)

# Task 3 verification: BLS published 2024 U.S. total covered (US000) annual averages
# Source: bls.gov/cew/publications/employment-and-wages-annual-averages/2024/chart-data.htm
bls_us000_emp   <- 154990441
bls_us000_wages <- 11714940541109
bls_us000_pay   <- bls_us000_wages / bls_us000_emp
qcew_tot_all    <- qcew_raw |> filter(industry_code == "10", str_sub(area_fips, 1, 2) <= "56", !str_ends(area_fips, "000"))
us_check <- list(
  our_pay_all    = sum(qcew_tot_all$total_annual_wages) / sum(qcew_tot_all$annual_avg_emplvl),  # counties + 999 rows
  our_emp_all    = sum(qcew_tot_all$annual_avg_emplvl),
  our_pay_county = with(filter(qcew, industry_code == "10"), sum(total_annual_wages) / sum(annual_avg_emplvl))
)

# Audit summary (raw vs. dropped vs. clean)
oews_det <- oews_nat |> filter(o_group == "detailed")
msa_det  <- oews_msa |> filter(o_group == "detailed")
qcew_dropped <- qcew_raw |> anti_join(qcew, by = c("area_fips", "industry_code"))
audit_summary <- tibble(
  `Audit Check` = c(
    "QCEW missing values",
    "QCEW non-county rows removed",
    "QCEW suppression (private industry rows)",
    "OEWS o_group filter (avoid double-counting)",
    "OEWS top-coded wages (>= $239,200)",
    "OEWS hourly-only occupations",
    "OEWS MSA small / suppressed cells",
    "Geography with no Census region"
  ),
  Result = c(
    sprintf("%s NAs across %s raw rows", comma(sum(is.na(qcew_raw))), comma(nrow(qcew_raw))),
    sprintf("%d '999' unknown-county + %d territory rows dropped -> %s rows, %s counties",
            sum(str_ends(qcew_dropped$area_fips, "999") & str_sub(qcew_dropped$area_fips, 1, 2) <= "56"),
            sum(str_sub(qcew_dropped$area_fips, 1, 2) > "56"),
            comma(nrow(qcew)), comma(n_distinct(qcew$area_fips))),
    paste(qcew |> filter(industry_code != "10") |> count(industry_clean) |>
            mutate(t = sprintf("%s: %s of %s counties", industry_clean, comma(n), comma(n_distinct(qcew$area_fips)))) |>
            pull(t), collapse = "; "),
    sprintf("National %s -> %s detailed; MSA %s -> %s detailed",
            comma(nrow(oews_nat)), comma(nrow(oews_det)), comma(nrow(oews_msa)), comma(nrow(msa_det))),
    sprintf("%d occupations with capped p90, %d with capped median: filled at cap & flagged, NOT dropped",
            sum(oews_nat_clean$top_coded), sum(oews_nat_clean$top_coded_median)),
    sprintf("%d occupations (e.g., actors) excluded from annual-wage measures", sum(oews_nat_clean$hourly_only)),
    sprintf("%s detailed rows dropped (median missing or < 30 workers) -> %s rows, %d occupations",
            comma(nrow(msa_det) - nrow(oews_msa_clean)), comma(nrow(oews_msa_clean)), n_distinct(oews_msa_clean$occ_code)),
    sprintf("Puerto Rico metros + Guam / PR / VI dropped -> %d metros, %d states (incl. DC)",
            nrow(msa_region), nrow(state_df))
  )
)

features_summary <- tibble(
  Feature = c("pay_skew", "spread_ratio / spread", "dollar_gap", "metro_skew", "metro_pay_premium",
              "share_retail / share_health / share_info", "log_spread", "top_coded flags", "region"),
  Meaning = c(
    "Mean / median pay. > 1 means top earners pull the average above the typical worker",
    "p90 / p10 pay: how many times more a senior earner makes than an entry-level earner",
    "p90 - p10 pay in dollars",
    "Employment-weighted average of within-occupation pay_skew for each metro",
    "Metro median / national median for the same occupation - 1 (controls for job mix)",
    "Industry share of total state employment (QCEW counties summed to states)",
    "log(p90 / p10): regression outcome, so coefficients read as % changes in the gap",
    "Marks occupations whose p90 or median hit the BLS $239,200 cap",
    "Census region via state FIPS / postal code (state_lookup)"
  )
)
# --- END STEP 1b -------------------------------------------------------------

filter_choices <- c("Total All Industries", sort(setdiff(unique(qcew$industry_clean), "Total All Industries")))

# Chart 1 display order (baseline first, then by median pay), short labels & colorblind-safe colors
industry_levels <- c("Total All Industries", "Retail Trade", "Healthcare Social Assistance", "Information Tech Media")
industry_labels <- c("All industries", "Retail", "Healthcare", "Info & Tech")
industry_colors <- setNames(c("#A0AEC0", "#E69F00", "#009E73", "#0072B2"), industry_levels)

# Chart 5: occupations found (with a pay premium) in at least 50 metros
scatter_choices <- oews_msa_clean |>
  filter(!is.na(metro_pay_premium)) |>
  count(occ_title) |>
  filter(n >= 50) |>
  pull(occ_title) |> sort()
region_colors <- c(Midwest = "#E69F00", Northeast = "#56B4E9", South = "#009E73", West = "#CC79A7")

# Chart 6: U.S. map. Lower 48 + DC get real outlines (maps package); states too
# small to hold text, plus Alaska and Hawaii (not in maps), get labeled callouts.
state_names <- tibble(state_abbr = c(state.abb, "DC"), state_name = c(state.name, "District of Columbia"))
state_shapes <- map_data("state") |>
  left_join(state_names |> mutate(region = tolower(state_name)), by = "region")

callout_states <- c("VT", "NH", "MA", "RI", "CT", "NJ", "DE", "MD", "DC")
# Where each state's label goes: inside the state (center), or in a callout column / inset
state_labels <- tibble(state_abbr = c(state.abb, "DC"),
                       x = c(state.center$x, -77.03), y = c(state.center$y, 38.90)) |>
  mutate(
    # nudge a few centers that sit badly in the default positions
    x = case_when(state_abbr == "FL" ~ -81.6, state_abbr == "MI" ~ -84.6, state_abbr == "LA" ~ -92.4,
                  state_abbr == "KY" ~ -85.0, state_abbr == "ID" ~ -114.6, TRUE ~ x),
    y = case_when(state_abbr == "FL" ~ 28.3, state_abbr == "MI" ~ 43.3, state_abbr == "LA" ~ 31.0,
                  state_abbr == "ID" ~ 43.8, TRUE ~ y),
    type = case_when(state_abbr %in% c("AK", "HI") ~ "inset",
                     state_abbr %in% callout_states ~ "callout",
                     TRUE ~ "inside"),
    # callout boxes stacked in the Atlantic; AK / HI boxes below the Southwest
    lab_x = case_when(type == "callout" ~ -66.5,
                      state_abbr == "AK" ~ -120.5, state_abbr == "HI" ~ -115.5, TRUE ~ x),
    lab_y = case_when(type == "callout" ~ 44.6 - 1.15 * (match(state_abbr, callout_states) - 1),
                      type == "inset" ~ 26.5, TRUE ~ y)
  )
stopifnot(setequal(state_labels$state_abbr, state_df$state_abbr))

chart6_vars <- list(
  spread       = list(label = "90/10 Pay Ratio",           noun = "the 90/10 pay ratio",       fmt = function(x) sprintf("%.1fx", x)),
  share_retail = list(label = "Retail Share of Jobs",      noun = "the retail share",          fmt = label_percent(accuracy = 0.1)),
  share_health = list(label = "Healthcare Share of Jobs",  noun = "the healthcare share",      fmt = label_percent(accuracy = 0.1)),
  share_info   = list(label = "Info & Tech Share of Jobs", noun = "the info & tech share",     fmt = label_percent(accuracy = 0.1))
)

# ==============================================================================
# STEP 2: RUN YOUR STATISTICAL HYPOTHESIS TESTS (Task 5A)
# ==============================================================================
fmt_p    <- function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))
usd      <- scales::label_dollar(accuracy = 1)
aov_stat <- function(m) { t <- broom::tidy(m); sprintf("F(%d, %d) = %.2f, %s", t$df[1], t$df[2], t$statistic[1], fmt_p(t$p.value[1])) }
grp_means <- function(df, y) df |> group_by(region) |> summarise(m = mean(.data[[y]]), .groups = "drop") |> arrange(m)

# H1: Is pay right-skewed by top earners? (H0: mean = median, i.e. log(skew) = 0)
skew_t         <- t.test(log(occ_groups$pay_skew), mu = 0, alternative = "greater")
skew_wx        <- wilcox.test(occ_groups$pay_skew, mu = 1, alternative = "greater")   # robustness
skew_group_aov <- aov(pay_skew ~ major_title, data = occ_groups)

# H2: Do regions matter for entry / typical / senior pay and for skew? (metros)
alpha_bonf      <- 0.05 / 3
p10_aov         <- aov(a_pct10  ~ region, data = msa_region)
median_aov      <- aov(a_median ~ region, data = msa_region)
p90_aov         <- aov(a_pct90  ~ region, data = msa_region)
skew_region_aov <- aov(metro_skew ~ region, data = msa_skew)

# H3: Does the pay gap (p90/p10) differ by region? (states)
gap_region_aov   <- aov(log_spread ~ region, data = state_df)
gap_region_tukey <- TukeyHSD(gap_region_aov)

# H4: Is industry concentration related to the pay gap? (states)
retail_gap_cor <- cor.test(state_df$log_spread, state_df$share_retail)

sm <- grp_means(state_df, "spread"); mm <- grp_means(msa_skew, "metro_skew")

# Sample size, p-value and significance level for each test (same order as the table rows).
# Tests 2a-2c share one question, so they use the Bonferroni-adjusted alpha.
aov_n   <- function(m) length(residuals(m))
aov_p   <- function(m) broom::tidy(m)$p.value[1]
test_n  <- c(nrow(occ_groups), aov_n(skew_group_aov), aov_n(p10_aov), aov_n(median_aov),
             aov_n(p90_aov), aov_n(skew_region_aov), aov_n(gap_region_aov), round(retail_gap_cor$parameter) + 2)
test_unit  <- c("occupations", "occupations", "metros", "metros", "metros", "metros", "states", "states")
test_p     <- c(skew_t$p.value, aov_p(skew_group_aov), aov_p(p10_aov), aov_p(median_aov), aov_p(p90_aov),
                aov_p(skew_region_aov), aov_p(gap_region_aov), retail_gap_cor$p.value)
test_alpha <- c(0.05, 0.05, alpha_bonf, alpha_bonf, alpha_bonf, 0.05, 0.05, 0.05)

hypothesis_results <- tibble(
  Test = c("1. One-sample t-test: log(pay skew) vs. 0",
           "1b. ANOVA: pay skew ~ occupation group",
           "2a. ANOVA: entry pay (p10) ~ region",
           "2b. ANOVA: typical pay (median) ~ region",
           "2c. ANOVA: senior pay (p90) ~ region",
           "2d. ANOVA: metro pay skew ~ region",
           "3. ANOVA: log pay gap (p90/p10) ~ region",
           "4. Correlation: log pay gap vs. retail share"),
  `Sample Size (n)` = sprintf("%s %s", comma(test_n), test_unit),
  `H0 vs. H1` = c("H0: mean pay = median pay in a typical occupation | H1: mean > median (top earners pull it up)",
                  "H0: all occupation groups have the same skew | H1: at least one differs",
                  "H0: same mean p10 in every region | H1: at least one region differs",
                  "H0: same mean median pay in every region | H1: at least one region differs",
                  "H0: same mean p90 in every region | H1: at least one region differs",
                  "H0: same mean within-job skew in every region | H1: at least one region differs",
                  "H0: same mean pay gap in every region | H1: at least one region differs",
                  "H0: no linear relationship (r = 0) | H1: r != 0"),
  `Statistic & p-value` = c(
    sprintf("t(%d) = %.1f, %s", round(skew_t$parameter), skew_t$statistic, fmt_p(skew_t$p.value)),
    aov_stat(skew_group_aov), aov_stat(p10_aov), aov_stat(median_aov), aov_stat(p90_aov),
    aov_stat(skew_region_aov), aov_stat(gap_region_aov),
    sprintf("r = %.2f, t(%d) = %.2f, %s", retail_gap_cor$estimate, round(retail_gap_cor$parameter), retail_gap_cor$statistic, fmt_p(retail_gap_cor$p.value))),
  `Decision` = if_else(test_p < test_alpha,
                       sprintf("Reject H0 (p < alpha = %s)", if_else(test_alpha == 0.05, "0.05", sprintf("%.4f, Bonferroni", test_alpha))),
                       sprintf("Fail to reject H0 (p >= alpha = %s)", if_else(test_alpha == 0.05, "0.05", sprintf("%.4f, Bonferroni", test_alpha)))),
  `Plain-English Conclusion` = c(
    sprintf("Reject H0. %.1f%% of occupations are right-skewed; mean pay is ~%.0f%% above the median on average (Wilcoxon agrees).",
            100 * mean(occ_groups$pay_skew > 1), 100 * (exp(skew_t$estimate) - 1)),
    sprintf("Reject H0. Most skewed: %s; least skewed: %s.", group_skew$major_title[1], group_skew$major_title[nrow(group_skew)]),
    sprintf("Reject H0 (Bonferroni alpha = %.4f). Region matters most at the bottom of the pay scale.", alpha_bonf),
    "Reject H0 (Bonferroni). Typical pay also differs by region, less strongly than entry pay.",
    "Reject H0 (Bonferroni). Senior pay differs least by region of the three.",
    sprintf("Reject H0. Skew is lowest in the %s (%.3f) and highest in the %s (%.3f): small in size but clear.",
            mm$region[1], mm$m[1], mm$region[nrow(mm)], mm$m[nrow(mm)]),
    sprintf("Reject H0. %s has the widest gap (%.2fx), %s the narrowest (%.2fx); only South vs. Midwest is significant in Tukey (p adj = %.4f).",
            sm$region[nrow(sm)], sm$m[nrow(sm)], sm$region[1], sm$m[1], gap_region_tukey$region["South-Midwest", "p adj"]),
    "Reject H0. States with more retail employment have narrower pay gaps (tested with controls in the lm() below)."
  )
)

us_spread <- with(filter(oews_nat, o_group == "total"), a_pct90 / a_pct10)
# --- END STEP 2 --------------------------------------------------------------




# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Pay Gaps & Geography", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Highlight Industry (Chart 1 & Task 3 cards)", choices = filter_choices, selected = "Total All Industries"),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        selectInput("scatter_occ", "Occupation (Chart 5)", choices = scatter_choices,
                    selected = "Software Developers"),
        sliderInput("scatter_min_emp", "Min. workers in metro (Chart 5)",
                    min = 30, max = 2000, value = 500, step = 10)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # STEP 3 (done): title, lens, and research questions
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Who Gets the Top Pay? Pay Skew, Pay Gaps & Geography in the U.S. Labor Market", style = "margin-top: 0; font-weight: 600;"),
            p("Focus area: Career Earnings & Pay Gaps with a Geographic Divide lens. We contrast entry-level (10th percentile), typical (median) and senior (90th percentile) annual pay across 831 occupations, 387 metro areas and 51 states, then ask whether a state's industry mix explains its pay gap. Datasets: BLS OEWS May 2024 (national, metro and state files) and BLS QCEW 2024 county annual averages.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Is pay skewed by top earners, i.e., does the average worker in an occupation earn more than the typical (median) worker, and where is the skew concentrated?"),
              tags$li("Does region matter for the earnings distribution: entry-level, typical and senior pay, and within-job skew?"),
              tags$li("Does the pay gap between senior and entry-level earners (p90 / p10) differ by region?"),
              tags$li("Does industry concentration (retail, healthcare, information/tech shares of employment) predict a state's pay gap once region is accounted for?")
            )
          )
        ),

        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),

        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("QCEW had no missing values; we removed state totals, 999 'unknown county' rows and territories, and note that BLS suppresses private industry rows in small counties. In OEWS we kept only detailed occupations so nested summary levels are not double-counted, switched to annual wages so annual-only jobs (e.g., teachers) stay in, and filled wages above the BLS $239,200 top code at the cap with a flag instead of dropping high earners."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Pay distribution measures (skew, spread, dollar gap), a job-mix-adjusted metro pay premium, and state industry shares built by summing QCEW counties to states."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): County Pay by Industry",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 380),
            uiOutput("chart_1_insight")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"),
            uiOutput("us000_check"),
            uiOutput("us000_suppression")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2 (Q1): Pay Skew by Occupation Group",
            status = "primary", solidHeader = TRUE, width = 6,
            radioButtons("chart2_weight", "Average each group's occupations",
                         choices = c("By workers (employment-weighted)" = "workers",
                                     "Equally (each occupation counts once)" = "occupations"),
                         selected = "workers", inline = TRUE),
            plotOutput("chart_2", height = 560),
            uiOutput("chart_2_insight")
          ),
          box(
            title = "Chart 3 (Q2): Regional Wage Differences",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            selectInput("heatmap_metric", "Show wages by", choices = c("Annual Wages ($)" = "wages", "Difference from Overall Metro Average (%)" = "percent"), selected = "wages"),
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "The South has the lowest average metropolitan
              wages across all three percentiles. The relative gap between the
              highest- and lowest-paying regions is largest at the 10th percentile
              (27.4%), suggesting that geographic wage differences may be particularly
              important for lower-paid workers. Compared with the overall metropolitan
              average, the Northeast and West exceed the benchmark across all three percentiles,
              while the South falls below it. The Midwest remains close to the benchmark at the 
              10th percentile and median but falls below it at the 90th percentile."
            )
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4 (Q1): Occupations with the Widest Wage Gaps",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            selectInput("chart4_group", "Occupation group:", choices = c("All Occupations", sort(unique(na.omit(occ_groups$major_title)))), selected = "All Occupations"),
            sliderInput("chart4_n", "Show top N occupations:", min = 5, max = 20, value = 15, step = 1),
            uiOutput("chart_4_container"),
            uiOutput("chart_4_insight")
          ),
          box(
            title = "Chart 5 (Q2): Metro Pay vs. Job Concentration",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 380),
            uiOutput("chart_5_insight")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6 (Q3 / Q4): Pay Gaps and Industry Mix by State",
            status = "primary", solidHeader = TRUE, width = 12,
            selectInput("chart6_var", "Map",
                        choices = setNames(names(chart6_vars), map_chr(chart6_vars, "label")),
                        selected = "spread"),
            plotOutput("chart_6", height = 560),
            uiOutput("chart_6_insight")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # STEP 5 (done): labels & prediction inputs match gap_lm
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("We test four claims in the order of our story: (1) pay is right-skewed by top earners, (2) region matters for entry, typical and senior pay, (3) the p90/p10 pay gap differs by region, and (4) industry concentration is related to the gap. Each row states H0 and H1, the result, and what it means. The three pay-level ANOVAs use a Bonferroni-adjusted alpha of 0.05 / 3."),
            tableOutput("hypothesis_test_table"),
            uiOutput("hypothesis_insight")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("lm() fits because the outcome, a state's log pay gap log(p90 / p10), is continuous, and the predictors are one categorical variable (Census region, dummy-coded with the Midwest as baseline) and three continuous industry shares. Logging the ratio reduces right skew and makes coefficients read as percentage changes in the gap. n = 51 (50 states + DC).", style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_region", "Census Region", choices = c("Midwest", "Northeast", "South", "West"), selected = "South"),
            sliderInput("pred_retail", "Retail share of employment (%)", min = 2, max = 15, value = round(100 * median(state_df$share_retail), 1), step = 0.1),
            sliderInput("pred_health", "Healthcare share of employment (%)", min = 8, max = 19, value = round(100 * median(state_df$share_health), 1), step = 0.1),
            sliderInput("pred_info", "Information/tech share of employment (%)", min = 0.5, max = 4.5, value = round(100 * median(state_df$share_info), 1), step = 0.1)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            uiOutput("lm_trend_text")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            uiOutput("lm_diag_text")
          )
        )
      )
    )
  )
)

# ==============================================================================
# STEP 6: SERVER LOGIC (REACTIVES, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(oews_msa_clean)), "OEWS Metro x Occupation Rows (clean)", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(qcew)), "QCEW County x Industry Rows (clean)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(sprintf("%s / %s / %s", comma(n_distinct(occ_groups$occ_code)), comma(nrow(msa_skew)), nrow(state_df)),
             "Occupations / Metros / States (incl. DC)", color = "purple", width = NULL)
  })

  output$audit_table    <- renderTable(audit_summary,    striped = TRUE, width = "100%")
  output$features_table <- renderTable(features_summary, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  filtered_data <- reactive({
    req(input$selected_industry)
    qcew |> filter(industry_clean == input$selected_industry, annual_avg_emplvl >= input$min_emp)
  })

  output$kpi_total_emp <- renderValueBox({
    d <- filtered_data()
    valueBox(comma(sum(d$annual_avg_emplvl)), sprintf("Workers in %s counties (%s)", comma(nrow(d)), input$selected_industry),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- filtered_data()
    v <- if (nrow(d) > 0) usd(sum(d$total_annual_wages) / sum(d$annual_avg_emplvl)) else "-"
    valueBox(v, "Typical Worker: Employment-Weighted Avg Pay", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    d <- filtered_data()
    v <- if (nrow(d) > 0) usd(median(d$avg_annual_pay)) else "-"
    valueBox(v, "Typical County: Unweighted Median Pay", color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    qcew |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(Industry = industry_clean) |>
      summarise(Counties = n(),
                unw = median(avg_annual_pay),
                wtd = sum(total_annual_wages) / sum(annual_avg_emplvl),
                .groups = "drop") |>
      mutate(gap = wtd / unw - 1) |>
      arrange(desc(gap)) |>
      transmute(Industry,
                Counties = comma(Counties),
                `Unweighted Median (county)` = usd(unw),
                `Weighted Average (worker)`  = usd(wtd),
                `Gap (%)` = percent(gap, accuracy = 0.1))
  }, striped = TRUE, width = "100%")

  output$us000_check <- renderUI({
    p(tags$b("BLS US000 verification: "),
      sprintf("Counties + '999' statewide rows give %s workers and %s average pay vs. BLS published %s and %s (difference %s). County-only rows (used above) give %s because the %s workers not assigned to a county are excluded.",
              comma(us_check$our_emp_all), usd(us_check$our_pay_all),
              comma(bls_us000_emp), usd(bls_us000_pay),
              percent(us_check$our_pay_all / bls_us000_pay - 1, accuracy = 0.01),
              usd(us_check$our_pay_county), comma(us_check$our_emp_all - sum(qcew$annual_avg_emplvl[qcew$industry_code == "10"]))),
      style = "margin-top: 8px; color: #4a5568; font-size: 12.5px;")
  })

  # Disclosure suppression:
  output$us000_suppression <- renderUI({
    n_cty <- n_distinct(qcew$area_fips)
    cnt   <- qcew |> count(industry_clean) |> deframe()
    p(tags$b("Disclosure suppression: "),
      sprintf("The all-industries row is published for all %s of %s counties, so our total can match BLS exactly. Private industry rows are withheld in small counties where they could reveal a single employer: retail is published for %s counties, info & tech for %s, and healthcare for only %s. Workers in withheld counties are missing from the industry figures above but are included in BLS's national totals.",
              comma(cnt[["Total All Industries"]]), comma(n_cty),
              comma(cnt[["Retail Trade"]]), comma(cnt[["Information Tech Media"]]),
              comma(cnt[["Healthcare Social Assistance"]])),
      style = "margin-top: 8px; color: #4a5568; font-size: 12.5px;")
  })

  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  # Chart 1: county pay for each industry.
  # Box = typical county, diamond = typical worker.
  chart1_data <- reactive({
    qcew |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      mutate(industry = factor(industry_clean, levels = industry_levels))
  })

  chart1_summary <- reactive({
    chart1_data() |>
      group_by(industry) |>
      summarise(counties = n(),
                unw = median(avg_annual_pay),
                wtd = sum(total_annual_wages) / sum(annual_avg_emplvl),
                .groups = "drop")
  })

  output$chart_1 <- renderPlot({
    d <- chart1_data()
    s <- chart1_summary()
    validate(need(nrow(d) > 0, "No counties meet the minimum-employment filter."))

    sel <- input$selected_industry
    # Highlight the chosen industry; "Total All Industries" means show all three at full strength
    hi <- if (sel == "Total All Industries") setdiff(industry_levels, "Total All Industries") else sel
    d <- d |> mutate(hl = industry %in% hi)
    s <- s |> mutate(hl = industry %in% hi)

    # x-axis labels carry the two Task 3 numbers so nothing overlaps the violins
    k <- label_dollar(scale = 1e-3, accuracy = 1, suffix = "k")
    x_labs <- setNames(sprintf("%s\nmedian county %s\nper worker %s", industry_labels[match(s$industry, industry_levels)], k(s$unw), k(s$wtd)),
                       as.character(s$industry))

    ggplot(d, aes(x = industry, y = avg_annual_pay, fill = industry)) +
      geom_violin(aes(alpha = hl), color = NA, scale = "width", width = 0.75, trim = TRUE) +
      geom_boxplot(width = 0.14, outlier.shape = NA, fill = "white", color = "#2d3748", alpha = 0.9, linewidth = 0.4) +
      geom_point(data = s, aes(x = industry, y = wtd), shape = 23, size = 3.6, fill = "#1a202c", color = "white", stroke = 0.8,
                 inherit.aes = FALSE) +
      scale_y_log10(labels = label_dollar(scale = 1e-3, accuracy = 1, suffix = "k"),
                    breaks = c(20e3, 30e3, 50e3, 75e3, 100e3, 150e3, 250e3, 500e3)) +
      scale_x_discrete(labels = x_labs) +
      scale_fill_manual(values = industry_colors, guide = "none") +
      scale_alpha_manual(values = c(`TRUE` = 0.85, `FALSE` = 0.25), guide = "none") +
      labs(title = "County Average Pay by Industry",
           subtitle = sprintf("County average pay, log scale (counties with >= %s workers)\nBox = median county  |  \u25C6 = average pay per worker",
                              comma(input$min_emp)),
           x = NULL, y = "County average annual pay",
           caption = "Source: BLS QCEW 2024 county annual averages") +
      theme_bls() +
      theme(axis.text.x = element_text(size = 8, lineheight = 1.1, color = "#2d3748"))
  }, res = 96)

  output$chart_1_insight <- renderUI({
    s <- chart1_summary() |> mutate(gap = wtd / unw - 1)
    g <- function(ind, col) s[[col]][s$industry == ind]
    req(nrow(s) == length(industry_levels))
    p(tags$b("Insight: "),
      sprintf("Tech workers earn %s on average, %.1f times the median tech county (%s), because tech jobs cluster in a few high-paying counties, which explains the wide and top-heavy shape. Retail and healthcare gaps are much smaller (%s and %s).",
              usd(g("Information Tech Media", "wtd")), g("Information Tech Media", "wtd") / g("Information Tech Media", "unw"),
              usd(g("Information Tech Media", "unw")),
              percent(g("Retail Trade", "gap"), accuracy = 1), percent(g("Healthcare Social Assistance", "gap"), accuracy = 1)),
      style = "margin-top: 8px; color: #4a5568;")
  })
  # Chart 2: pay skew (mean / median) for each occupation group, employment-weighted
  # across its occupations. Bars start at "mean = median" (0%).
  # Shorter group names so each bar label fits on one line
  short_group <- function(x) {
    x |>
      str_replace("Arts, Design, Entertainment, Sports, and Media", "Arts, Design & Media") |>
      str_replace("Building and Grounds Cleaning and Maintenance", "Building & Grounds Maintenance") |>
      str_replace("Educational Instruction and Library", "Education & Library") |>
      str_replace("Healthcare Practitioners and Technical", "Healthcare Practitioners") |>
      str_replace("Food Preparation and Serving Related", "Food Preparation & Serving") |>
      str_replace("Business and Financial Operations", "Business & Financial") |>
      str_replace("Office and Administrative Support", "Office & Admin Support") |>
      str_replace("Installation, Maintenance, and Repair", "Installation & Repair") |>
      str_replace(" and Related$", "") |>
      str_replace(",? and ", " & ")
  }

  # Occupations whose median is capped at $239,200: median understated, so skew overstated
  capped_median_n <- occ_groups |> group_by(major_title) |> summarise(capped_med = sum(top_coded_median), .groups = "drop")

  # Two ways to average a group's occupations: weighted by workers (group_skew) or
  # each occupation counting once. Ranks keep both so the insight can name the biggest mover.
  chart2_both <- occ_groups |>
    group_by(major_title) |>
    summarise(skew_workers     = weighted.mean(pay_skew, tot_emp),
              skew_occupations = mean(pay_skew),
              capped_med       = sum(top_coded_median), .groups = "drop") |>
    mutate(rank_workers = rank(-skew_workers), rank_occupations = rank(-skew_occupations),
           short = short_group(major_title))

  chart2_data <- reactive({
    req(input$chart2_weight)
    chart2_both |>
      mutate(pay_skew = .data[[paste0("skew_", input$chart2_weight)]],
             group = paste0(short, if_else(capped_med > 0, " *", "")),
             group = fct_reorder(group, pay_skew))
  })

  skew_fmt <- function(x) percent(x - 1, accuracy = 1)

  output$chart_2 <- renderPlot({
    d <- chart2_data()
    ggplot(d, aes(x = pay_skew, y = group)) +
      geom_segment(aes(x = 1, xend = pay_skew, yend = group), linewidth = 4.2, color = "#2b6cb0") +
      geom_text(aes(label = skew_fmt(pay_skew)), hjust = -0.15, size = 3, color = "#2d3748") +
      scale_x_continuous(labels = skew_fmt, expand = expansion(mult = c(0, 0.14)), limits = c(1, NA)) +
      labs(title = "Pay Skew by Occupation Group",
           subtitle = sprintf("How far mean pay sits above median pay (%s)",
                              if_else(input$chart2_weight == "workers", "occupations weighted by workers",
                                      "each occupation counts once")),
           x = NULL, y = NULL,
           caption = sprintf("* Includes %d occupations with median pay capped at $239,200, so skew is overstated.\nSource: BLS OEWS May 2024.",
                             sum(d$capped_med))) +
      theme_bls(base_size = 11) +
      theme(axis.text.y = element_text(size = 9, color = "#2d3748"),
            plot.title.position = "plot", plot.caption.position = "plot",
            panel.grid.major.y = element_blank())
  }, res = 96)

  output$chart_2_insight <- renderUI({
    d  <- chart2_data() |> arrange(desc(pay_skew))
    mv <- chart2_both |> slice_max(abs(rank_workers - rank_occupations), n = 1, with_ties = FALSE)
    p(tags$b("Insight: "),
      sprintf("Mean pay is above median pay in all %d groups, so top earners pull the average up everywhere. Skew is largest in %s (mean %s above median) and smallest in %s (%s). ",
              nrow(d), d$short[1], skew_fmt(d$pay_skew[1]), d$short[nrow(d)], skew_fmt(d$pay_skew[nrow(d)])),
      sprintf("Counting each occupation once moves %s from #%d to #%d, because its small, highly paid specialties count as much as its large ones.",
              mv$short, as.integer(mv$rank_workers), as.integer(mv$rank_occupations)),
      style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart_3 <- renderPlot({
    regional_pay <- msa_region |>
      group_by(region) |>
      summarise(
        a_pct10 = mean(a_pct10, na.rm = TRUE),
        a_median = mean(a_median, na.rm = TRUE),
        a_pct90 = mean(a_pct90, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(
        cols = c(a_pct10, a_median, a_pct90),
        names_to = "percentile",
        values_to = "pay"
      )
    
    national_pay <- msa_region |>
      summarise(
        a_pct10 = mean(a_pct10, na.rm = TRUE),
        a_median = mean(a_median, na.rm = TRUE),
        a_pct90 = mean(a_pct90, na.rm = TRUE)
      ) |>
      pivot_longer(
        cols = everything(),
        names_to = "percentile",
        values_to = "national_pay"
      )
    
    regional_pay <- regional_pay |>
      left_join(national_pay, by = "percentile") |>
      mutate(
        pay_difference = pay / national_pay - 1,
        percentile = factor(
          percentile,
          levels = c("a_pct10", "a_median", "a_pct90"),
          labels = c("10th Percentile", "Median", "90th Percentile")
        ),
        region = factor(
          region,
          levels = c("South", "Midwest", "West", "Northeast")
      ))
    
    if (input$heatmap_metric == "wages") {
      
      ggplot(regional_pay,
             aes(x = percentile, y = region, fill = pay)) +
        geom_tile(color = "white", linewidth = 1) +
        geom_text(aes(label = dollar(pay)), color = "white") +
        scale_fill_gradient(
          low = "#7899B8",
          high = "#123B60",
          labels = label_dollar(scale = 1/1000, suffix = "k"),
          breaks = c(30000, 50000, 70000, 90000, 110000),
          guide = guide_colorbar(barwidth = 12, barheight = 0.8)) +
        labs(
          title = "Annual Wages by Census Region",
          subtitle = "Average metropolitan wage percentiles",
          x = NULL,
          y = NULL,
          fill = "Annual Wage",
          caption = "Source: BLS May 2024 OEWS"
        ) +
        theme_bls() + 
        theme(
          panel.grid = element_blank(),
          axis.ticks = element_blank()
        )
      
    } else {
      
      ggplot(regional_pay,
             aes(x = percentile, y = region,
                 fill = pay_difference)) +
        geom_tile(color = "white", linewidth = 1) +
        geom_text(aes(label = percent(pay_difference,
                                      accuracy = 0.1))) +
        scale_fill_gradient2(
          low = "#D97706",
          mid = "white",
          high = "#0072B2",
          midpoint = 0,
          labels = label_percent(),
          guide = guide_colorbar(
            barwidth = 12,
            barheight = 0.8
          )
        ) +
        labs(
          title = "Regional Wages Relative to Overall Metro Average",
          subtitle = "Percentage difference at each wage percentile",
          x = NULL,
          y = NULL,
          fill = "Difference",
          caption = "Source: BLS May 2024 OEWS"
        ) +
        theme_bls() +
        theme(
          panel.grid = element_blank(),
          axis.ticks = element_blank()
        )
    }
    
  }, res = 96)
  
  output$chart_4_container <- renderUI({
    plotOutput(
      "chart_4",
      height = paste0(200 + 55 * input$chart4_n, "px")
    )
  })
  
  chart4_data <- reactive({
    
    occupation_pay <- occ_groups |>
      filter(
        !hourly_only,
        a_pct10 > 0,
        a_pct10 < 239200,
        a_pct10 <= a_median,
        a_median <= a_pct90
      )
    
    if (input$chart4_group != "All Occupations") {
      occupation_pay <- occupation_pay |>
        filter(major_title == input$chart4_group)
    }
    
    occupation_pay <- occupation_pay |>
      arrange(desc(dollar_gap)) |>
      slice_head(n = input$chart4_n) |>
      mutate(
        occ_title = factor(
          occ_title,
          levels = rev(occ_title)
        )
      )
    
    occupation_pay
  })
  
  output$chart_4 <- renderPlot({
    
    occupation_pay <- chart4_data()
    
    validate(
      need(nrow(occupation_pay) > 0,
           "No occupations with complete wage ranges.")
    )
    
    ggplot(occupation_pay, aes(y = occ_title)) +
      
      geom_segment(
        aes(
          x = a_pct10,
          xend = a_pct90,
          yend = occ_title
        ),
        color = "gray70",
        linewidth = 1.5
      ) +
      
      geom_point(
        aes(x = a_pct10, color = "10th Percentile"),
        size = 3
      ) +
      
      geom_point(
        aes(x = a_pct90, color = "90th Percentile", shape = if_else(top_coded, "Capped", "Exact")),
        size = 3
      ) +
      
      scale_shape_manual(
        values = c("Exact" = 16, "Capped" = 17),
        guide = "none"
      ) +
      
      scale_color_manual(
        values = c(
          "10th Percentile" = "#D97706",
          "90th Percentile" = "#0072B2"
        ),
        breaks = c(
          "10th Percentile",
          "90th Percentile"
        ),
        guide = guide_legend(nrow = 1)) +
      
      scale_x_continuous(labels = label_dollar(scale = 1/1000, suffix = "k")) +
      
      scale_y_discrete(labels = function(x) str_wrap(x, width = 28)) +
      
      labs(
        title = "Occupations with the Widest Wage Gaps",
        subtitle = paste(
          "Top", nrow(occupation_pay), "|",
          input$chart4_group
        ),
        x = "Annual Wage ($)",
        y = NULL,
        color = NULL,
        caption = paste0(
          "Source: BLS May 2024 OEWS\n", "Triangles indicate capped wages ($239,200+).\n",
          "Capped wage gaps represent lower bounds.")
      ) +
      
      theme_bls() +
      
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(size = 9, lineheight = 0.9),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.title = element_text(size = 13),
        plot.subtitle = element_text(size = 10),
        plot.caption = element_text(size = 8),
        legend.position = "top",
        legend.location = "plot",
        legend.justification = "center",
        legend.text = element_text(size = 9)
      )
    
  }, res = 96)
  
  output$chart_4_insight <- renderUI({
    
    occupation_pay <- chart4_data()
    
    validate(
      need(nrow(occupation_pay) > 0,
           "No occupations with available wage ranges.")
    )
    
    widest_gap <- occupation_pay |>
      slice_head(n = 1)
    
    if (widest_gap$top_coded) {
      
      insight <- sprintf(
        paste0(
          "%s has the largest displayed wage gap ",
          "in the selected group. Its 10th percentile ",
          "wage is %s, while its 90th percentile wage ",
          "is at least %s, resulting in a wage gap ",
          "of at least %s. The actual wage gap may ",
          "be larger due to the BLS reporting limit."
        ),
        as.character(widest_gap$occ_title),
        dollar(widest_gap$a_pct10),
        dollar(widest_gap$a_pct90),
        dollar(widest_gap$dollar_gap)
      )
      
    } else {
      
      insight <- sprintf(
        paste0(
          "%s has the largest displayed wage gap ",
          "in the selected group. Its 10th percentile ",
          "wage is %s, compared to %s at the 90th ",
          "percentile, a difference of %s. The 90th ",
          "percentile wage is %.2f times the 10th ",
          "percentile wage."
        ),
        as.character(widest_gap$occ_title),
        dollar(widest_gap$a_pct10),
        dollar(widest_gap$a_pct90),
        dollar(widest_gap$dollar_gap),
        widest_gap$spread_ratio
      )
      
    }
    
    p(
      tags$b("Insight: "),
      insight,
      " This highlights the substantial wage inequality
    that can exist within individual occupations.",
      style = "margin-top: 8px; color: #4a5568;"
    )
    
  })
  # Chart 5: for one occupation, each dot is a metro. x = location quotient
  # (job concentration vs. the U.S.), y = metro median pay vs. U.S. median.
  chart5_data <- reactive({
    req(input$scatter_occ, input$scatter_min_emp)
    oews_msa_clean |>
      filter(occ_title == input$scatter_occ,
             tot_emp >= input$scatter_min_emp,
             !is.na(loc_quotient), loc_quotient > 0,
             !is.na(metro_pay_premium)) |>
      inner_join(state_lookup |> select(state_abbr, region), by = c("prim_state" = "state_abbr")) |>  # drops Puerto Rico
      mutate(metro = str_remove(area_title, "-.*(?=,)"))  # "San Jose-Sunnyvale-..., CA" -> "San Jose, CA"
  })

  output$chart_5 <- renderPlot({
    d <- chart5_data()
    validate(need(nrow(d) >= 3, "Fewer than 3 metros meet the filter. Lower the minimum workers or pick another occupation."))
    lab <- d |> slice_max(abs(metro_pay_premium), n = 4)

    ggplot(d, aes(loc_quotient, metro_pay_premium, color = region)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
      geom_point(size = 2.4, alpha = 0.8) +
      # Ring the labeled metros so each label clearly points at its dot
      geom_point(data = lab, shape = 21, size = 3.6, stroke = 1, color = "#1a202c", fill = NA) +
      # Dark text on a white box, pushed above (premium) or below (discount) the cloud of dots
      geom_label_repel(data = lab, inherit.aes = FALSE,
                       mapping = aes(loc_quotient, metro_pay_premium, label = metro),
                       nudge_y = if_else(lab$metro_pay_premium >= 0, 0.08, -0.08),
                       size = 3.2, color = "#1a202c", fill = alpha("white", 0.9),
                       label.size = 0, label.padding = unit(0.15, "lines"),
                       box.padding = 0.4, point.padding = 0.3, min.segment.length = 0,
                       segment.color = "#4a5568", max.overlaps = Inf, seed = 1) +
      scale_x_log10() +
      scale_y_continuous(labels = label_percent(accuracy = 1), expand = expansion(mult = c(0.15, 0.15))) +
      scale_color_manual(values = region_colors) +
      labs(title = input$scatter_occ,
           subtitle = sprintf("Each dot is a metro with at least %s workers in this job",
                              comma(input$scatter_min_emp)),
           x = "Location quotient (log scale; 1 = U.S. average)",
           y = "Median pay vs. U.S. median",
           color = "Region",
           caption = "Source: U.S. Bureau of Labor Statistics, OEWS May 2024") +
      theme_bls() +
      theme(plot.title.position = "plot", plot.caption.position = "plot")
  }, res = 96)

  output$chart_5_insight <- renderUI({
    d <- chart5_data()
    req(nrow(d) >= 3)
    r   <- cor(log(d$loc_quotient), d$metro_pay_premium)
    hi  <- d |> slice_max(metro_pay_premium, n = 1, with_ties = FALSE)
    lo  <- d |> slice_min(metro_pay_premium, n = 1, with_ties = FALSE)
    dir <- if (r > 0.1) "tend to pay more" else if (r < -0.1) "tend to pay less" else "pay about the same"
    p(tags$b("Insight: "),
      sprintf("Across %d metros, places where this job is more concentrated %s (r = %.2f). %s pays %s %s the U.S. median; %s pays %s %s.",
              nrow(d), dir, r,
              hi$metro, percent(abs(hi$metro_pay_premium), accuracy = 1), if (hi$metro_pay_premium >= 0) "above" else "below",
              lo$metro, percent(abs(lo$metro_pay_premium), accuracy = 1), if (lo$metro_pay_premium >= 0) "above" else "below"),
      style = "margin-top: 8px; color: #4a5568;")
  })
  # Chart 6: tile-grid map of one state measure, picked from the dropdown
  # Colors span the 5th-95th percentile so one outlier (e.g., DC) doesn't wash out
  # every other state; states beyond that range take the end color.
  chart6_data <- reactive({
    req(input$chart6_var)
    d <- state_df |>
      mutate(value = .data[[input$chart6_var]]) |>
      inner_join(state_labels, by = "state_abbr")
    lims <- quantile(d$value, c(0.05, 0.95))
    d |> mutate(lo = lims[1], hi = lims[2],
                dark = rescale(squish(value, lims), from = lims) > 0.55)  # white text on dark fills
  })

  output$chart_6 <- renderPlot({
    d   <- chart6_data()
    v   <- chart6_vars[[input$chart6_var]]
    shp <- state_shapes |> inner_join(d |> select(state_abbr, value), by = "state_abbr")
    ins <- d |> filter(type == "inside")
    box <- d |> filter(type != "inside")      # callouts + AK / HI
    cap <- if (str_starts(input$chart6_var, "share_")) {
      "Source: BLS QCEW 2024. Shares use private jobs in counties BLS publishes;\nsmall-county suppression understates them in rural states."
    } else {
      "Source: BLS OEWS May 2024 (state, all occupations)."
    }

    ggplot() +
      geom_polygon(data = shp, aes(long, lat, group = group, fill = value), color = "white", linewidth = 0.3) +
      # leader lines from small states to their callout boxes
      geom_segment(data = filter(box, type == "callout"), aes(x = x, y = y, xend = lab_x - 0.9, yend = lab_y),
                   color = "#718096", linewidth = 0.3) +
      geom_text(data = ins, aes(x, y + 0.35, label = state_abbr, color = dark), fontface = "bold", size = 3.2) +
      geom_text(data = ins, aes(x, y - 0.45, label = v$fmt(value), color = dark), size = 2.7) +
      geom_label(data = box, aes(lab_x, lab_y, label = paste(state_abbr, v$fmt(value)), fill = value, color = dark),
                 size = 3, fontface = "bold", border.colour = NA, label.r = unit(0.1, "lines"),
                 label.padding = unit(0.2, "lines"), show.legend = FALSE) +
      annotate("text", x = -118, y = 28.2, label = "Alaska & Hawaii", size = 2.8, color = "#4a5568") +
      scale_fill_gradient(low = "#E3EEF7", high = "#123B60", labels = v$fmt,
                          limits = c(d$lo[1], d$hi[1]), oob = squish,
                          guide = guide_colorbar(barwidth = 0.8, barheight = 12)) +
      scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#1a202c"), guide = "none") +
      coord_quickmap(xlim = c(-125, -63.5), ylim = c(25, 49.5), clip = "off") +
      labs(title = sprintf("%s by State", v$label), subtitle = "50 states + DC",
           fill = NULL, caption = cap) +
      theme_bls() +
      theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank(),
            legend.position = "right",
            plot.title.position = "plot", plot.caption.position = "plot")
  }, res = 96)

  output$chart_6_insight <- renderUI({
    d  <- chart6_data() |> arrange(desc(value))
    v  <- chart6_vars[[input$chart6_var]]
    hi <- d[1, ]; lo <- d[nrow(d), ]
    first <- sprintf("%s is highest in %s (%s) and lowest in %s (%s).",
                     str_to_sentence(v$noun), hi$area_title, v$fmt(hi$value), lo$area_title, v$fmt(lo$value))
    second <- if (str_starts(input$chart6_var, "share_")) {
      r <- cor(d$value, d$log_spread)
      sprintf(" States with a higher %s have %s pay gaps (r = %.2f with the log 90/10 ratio).",
              str_remove(v$noun, "^the "),
              if (r > 0.1) "wider" else if (r < -0.1) "narrower" else "about the same", r)
    } else {
      rg <- d |> group_by(region) |> summarise(m = mean(value), .groups = "drop") |> arrange(desc(m))
      sprintf(" By region, the average is highest in the %s (%s) and lowest in the %s (%s).",
              rg$region[1], v$fmt(rg$m[1]), rg$region[nrow(rg)], v$fmt(rg$m[nrow(rg)]))
    }
    p(tags$b("Insight: "), first, second, style = "margin-top: 8px; color: #4a5568;")
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TESTS (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable(hypothesis_results, striped = TRUE, width = "100%")

  # ============================================================================
  # STEP 7 (LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Does industry concentration (and region) predict a state's pay gap?
  gap_lm        <- lm(log_spread ~ region + share_retail + share_health + share_info, data = state_df)
  gap_lm_glance <- broom::glance(gap_lm)
  gap_lm_tidy   <- broom::tidy(gap_lm, conf.int = TRUE)
  gap_lm_aug    <- broom::augment(gap_lm, data = state_df)
  gap_lm_no_dc  <- update(gap_lm, data = filter(state_df, state_abbr != "DC"))   # robustness: DC is influential
  resid_shapiro <- shapiro.test(residuals(gap_lm))
  share_labels  <- c(share_retail = "retail", share_health = "healthcare", share_info = "information/tech")
  # --- END STEP 7 -------------------------------------------------------------

  output$hypothesis_insight <- renderUI({
    top3 <- head(group_skew$major_title, 3); bot3 <- rev(tail(group_skew$major_title, 3))
    reg_pay <- msa_region |> group_by(region) |> summarise(p10 = mean(a_pct10), p90 = mean(a_pct90), .groups = "drop")
    hi10 <- slice_max(reg_pay, p10, n = 1); lo10 <- slice_min(reg_pay, p10, n = 1)
    hi90 <- slice_max(reg_pay, p90, n = 1); lo90 <- slice_min(reg_pay, p90, n = 1)
    st_reg <- state_df |> group_by(region) |> summarise(p10 = mean(a_pct10), p90 = mean(a_pct90), .groups = "drop")
    south_pct  <- exp(gap_lm_tidy$estimate[gap_lm_tidy$term == "regionSouth"]) - 1
    retail_pct <- 1 - exp(0.01 * gap_lm_tidy$estimate[gap_lm_tidy$term == "share_retail"])
    div(style = "margin-top: 10px; color: #334155;",
      h4("What the tests tell us", style = "font-weight: 600; margin-top: 4px;"),
      tags$ul(
        tags$li(tags$b("Top earners skew pay almost everywhere. "),
                sprintf("In %.1f%% of occupations the average worker out-earns the typical (median) worker, by about %.0f%% on average. The skew is strongest in %s (fields with a few very high earners at the top) and weakest in %s, where pay is more standardized.",
                        100 * mean(occ_groups$pay_skew > 1), 100 * (exp(skew_t$estimate) - 1),
                        paste(top3, collapse = "; "), paste(bot3, collapse = "; "))),
        tags$li(tags$b("Where you live matters most at the bottom of the pay scale. "),
                sprintf("Entry-level (p10) pay is %s higher in the %s than in the %s, but senior (p90) pay differs by only %s between the %s and the %s. The F-statistics fall from %.0f (p10) to %.0f (median) to %.0f (p90).",
                        percent(hi10$p10 / lo10$p10 - 1, accuracy = 1), hi10$region, lo10$region,
                        percent(hi90$p90 / lo90$p90 - 1, accuracy = 1), hi90$region, lo90$region,
                        broom::tidy(p10_aov)$statistic[1], broom::tidy(median_aov)$statistic[1], broom::tidy(p90_aov)$statistic[1])),
        tags$li(tags$b("The South has the widest pay gap. "),
                sprintf("A senior earner in a typical Southern state makes %.2f times an entry-level earner, vs. %.2f times in the Midwest. The South pulls apart at both ends: its average state entry pay (%s) is the lowest of any region, while its senior pay (%s) is above the Midwest's (%s). It is also the region with the highest within-job skew.",
                        sm$m[sm$region == "South"], sm$m[sm$region == "Midwest"], usd(st_reg$p10[st_reg$region == "South"]), usd(st_reg$p90[st_reg$region == "South"]), usd(st_reg$p90[st_reg$region == "Midwest"]))),
        tags$li(tags$b("Industry mix explains part of the gap, but not the South's. "),
                sprintf("States with more retail employment have narrower gaps (r = %.2f): each extra point of retail share narrows the gap by about %s. Even holding industry mix fixed, Southern states' gaps are %s wider than the Midwest's, so the South's gap is not just a story about which industries are there.",
                        retail_gap_cor$estimate, percent(retail_pct, accuracy = 0.1), percent(south_pct, accuracy = 0.1)))
      ),
      p(tags$i("All results are cross-sectional (2024) and observational: they show associations between places and pay, not causes."),
        style = "font-size: 12px; color: #64748b; margin-bottom: 0;")
    )
  })

  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", gap_lm_glance$adj.r.squared), "Adjusted R² (from broom::glance)", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(gap_lm_glance$nobs, "Model Sample Size (N states incl. DC)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %.1f, %s", gap_lm_glance$statistic, fmt_p(gap_lm_glance$p.value)), "F-Statistic & p-value", color = "green", width = NULL)
  })

  output$lm_equation <- renderUI({
    b <- setNames(gap_lm_tidy$estimate, gap_lm_tidy$term)
    p(tags$b("Fitted equation: "),
      sprintf("log(p90/p10) = %.3f %+.3f*Northeast %+.3f*South %+.3f*West %+.2f*share_retail %+.2f*share_health %+.2f*share_info  (Midwest = baseline; shares as proportions)",
              b["(Intercept)"], b["regionNortheast"], b["regionSouth"], b["regionWest"],
              b["share_retail"], b["share_health"], b["share_info"]),
      style = "color: #1e293b; font-family: monospace; font-size: 12.5px;")
  })

  output$lm_coef_table <- renderTable({
    gap_lm_tidy |>
      mutate(pct = case_when(str_starts(term, "region") ~ exp(estimate) - 1,
                             str_starts(term, "share_") ~ exp(0.01 * estimate) - 1),
             meaning = case_when(
               term == "(Intercept)" ~ "Baseline log gap for a Midwest state with 0% in all three industries (not meaningful on its own)",
               str_starts(term, "region") ~ sprintf("%s states' pay gap is %s %s than the Midwest's, holding industry mix fixed",
                                                    str_remove(term, "region"), percent(abs(pct), accuracy = 0.1),
                                                    if_else(pct > 0, "wider", "narrower")),
               TRUE ~ sprintf("+1 percentage point of %s employment -> pay gap %s by %s",
                              share_labels[term], if_else(pct > 0, "widens", "narrows"), percent(abs(pct), accuracy = 0.1))
             )) |>
      transmute(Term = term,
                Estimate = sprintf("%.4f", estimate),
                `Std. Error` = sprintf("%.4f", std.error),
                `t-statistic` = sprintf("%.2f", statistic),
                `95% CI` = sprintf("[%.3f, %.3f]", conf.low, conf.high),
                `p-value` = fmt_p(p.value),
                Significant = if_else(p.value < 0.05, "Yes", "No"),
                `Plain-English Meaning` = meaning)
  }, striped = TRUE, width = "100%")

  pred_newdata <- reactive({
    tibble(region       = input$pred_region,
           share_retail = input$pred_retail / 100,
           share_health = input$pred_health / 100,
           share_info   = input$pred_info / 100)
  })
  pred_result <- reactive({
    as_tibble(exp(predict(gap_lm, newdata = pred_newdata(), interval = "confidence")))   # back to the p90/p10 scale
  })

  output$pred_table <- renderTable({
    pr <- pred_result()
    region_avg <- mean(state_df$spread[state_df$region == input$pred_region])
    tibble(
      Metric = c("Predicted pay gap (p90 / p10)", "95% Confidence Interval",
                 sprintf("Benchmark: actual average of %s states", input$pred_region),
                 "Benchmark: all U.S. workers (OEWS national)"),
      Value  = c(sprintf("%.2fx: a 90th-percentile earner makes %.2f times a 10th-percentile earner", pr$fit, pr$fit),
                 sprintf("%.2fx to %.2fx", pr$lwr, pr$upr),
                 sprintf("%.2fx (prediction is %s %s it)", region_avg, percent(abs(pr$fit / region_avg - 1), accuracy = 0.1), if_else(pr$fit >= region_avg, "above", "below")),
                 sprintf("%.2fx (national pooling adds between-state differences, so it exceeds most states)", us_spread))
    )
  }, striped = TRUE, width = "100%")

  output$lm_trend_text <- renderUI({
    b <- gap_lm_tidy |> filter(term == "share_retail")
    p(tags$b("Insight: "),
      sprintf("Retail share and the pay gap move in opposite directions (r = %.2f). Holding region and the other shares fixed, each extra percentage point of retail employment narrows the gap by %s (p %s).",
              retail_gap_cor$estimate, percent(1 - exp(0.01 * b$estimate), accuracy = 0.1),
              if_else(b$p.value < 0.001, "< 0.001", sprintf("= %.3f", b$p.value))),
      style = "margin-top: 8px; color: #4a5568;")
  })

  output$lm_diag_text <- renderUI({
    top_cook <- gap_lm_aug |> slice_max(.cooksd, n = 1)
    no_dc    <- broom::tidy(gap_lm_no_dc) |> filter(term == "share_retail")
    p(tags$b("Diagnostics & Limitations: "),
      sprintf("Residuals are roughly normal (Shapiro-Wilk p = %.3f). %s is highly influential (Cook's D = %.2f: widest gap, tiny retail share because federal jobs dominate); dropping it makes the retail effect stronger (%.2f, %s), so the finding does not depend on it. Limitations: only %d states, so the model has little power for interactions; healthcare shares are understated where BLS suppresses small counties; industry shares are private-sector while totals include government; omitted variables (education mix, cost of living, minimum wages, unionization) could drive both industry mix and the gap; results describe states, not individual workers.",
              resid_shapiro$p.value, top_cook$state_abbr, top_cook$.cooksd,
              no_dc$estimate, fmt_p(no_dc$p.value), gap_lm_glance$nobs),
      style = "margin-top: 8px; color: #4a5568;")
  })

  # --- Model plots ------------------------------------------------------------
  col_focus <- "#257de0"   # blue: highlighted group
  col_alt   <- "#f47230"   # orange: comparison group
  col_muted <- "#cbd5e1"   # gray: context marks
  ink_1 <- "#191919"; ink_2 <- "#666666"

  output$pred_plot <- renderPlot({
    pr  <- pred_result()
    reg <- input$pred_region
    region_avg <- mean(state_df$spread[state_df$region == reg])
    d <- state_df |> mutate(group = factor(if_else(region == reg, paste(reg, "states"), "Other states"),
                                           levels = c(paste(reg, "states"), "Other states")))
    ggplot(d, aes(x = spread, fill = group)) +
      annotate("rect", xmin = pr$lwr, xmax = pr$upr, ymin = -Inf, ymax = Inf, fill = col_focus, alpha = 0.12) +
      geom_histogram(binwidth = 0.1, boundary = 3, color = "white", linewidth = 0.5) +
      geom_vline(xintercept = region_avg, linetype = "dashed", color = ink_2, linewidth = 0.6) +
      geom_vline(xintercept = pr$fit, color = ink_1, linewidth = 0.9) +
      scale_fill_manual(values = setNames(c(col_focus, col_muted), levels(d$group)), name = NULL) +
      scale_x_continuous(labels = function(x) paste0(x, "x")) +
      scale_y_continuous(breaks = scales::breaks_pretty(), expand = expansion(mult = c(0, 0.08))) +
      labs(title = sprintf("Predicted pay gap: %.2fx (95%% CI %.2fx to %.2fx)", pr$fit, pr$lwr, pr$upr),
           subtitle = sprintf("vs. actual %s average of %.2fx, among all 51 states", reg, region_avg),
           x = "Pay gap (p90 / p10)", y = "Number of states",
           caption = str_wrap("Solid line = model prediction (shaded band = 95% CI); dashed line = actual regional average. Source: BLS OEWS May 2024, QCEW 2024.", 85)) +
      theme_bls()
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    d <- state_df |> mutate(group = factor(if_else(region == "South", "South", "Other regions"), levels = c("South", "Other regions")))
    lab <- bind_rows(d |> filter(state_abbr == "DC"), d |> slice_max(share_retail, n = 1),
                     d |> slice_max(spread, n = 2), d |> slice_min(spread, n = 2)) |>
           distinct(state_abbr, .keep_all = TRUE)
    ggplot(d, aes(x = 100 * share_retail, y = spread)) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = ink_2, fill = col_muted, linewidth = 0.8) +
      geom_point(aes(color = group, shape = group), size = 2.6) +
      geom_text(data = lab, aes(label = state_abbr), color = ink_1, size = 3.1, nudge_y = 0.018, show.legend = FALSE) +
      scale_color_manual(values = c(South = col_alt, `Other regions` = col_focus), name = NULL) +
      scale_shape_manual(values = c(South = 17, `Other regions` = 16), name = NULL) +
      scale_y_log10(labels = function(x) paste0(x, "x"), breaks = c(3, 3.5, 4, 4.5, 5)) +
      scale_x_continuous(labels = function(x) paste0(x, "%")) +
      labs(title = "More retail employment, narrower pay gap",
           subtitle = sprintf("Each point is a state (n = %d); line = linear fit across all states (r = %.2f)", nrow(d), retail_gap_cor$estimate),
           x = "Retail share of state employment (QCEW 2024)", y = "Pay gap (p90 / p10, log scale)",
           caption = str_wrap("DC (far left) has the lowest retail share and the widest gap. Southern states (triangles) sit above the line.", 85)) +
      theme_bls()
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    d   <- gap_lm_aug
    lab <- d |> slice_max(.cooksd, n = 3)
    ggplot(d, aes(x = .fitted, y = .resid)) +
      geom_hline(yintercept = 0, color = ink_2, linewidth = 0.6) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = ink_2, linewidth = 0.7, linetype = "dashed") +
      geom_point(color = col_focus, size = 2.6) +
      geom_point(data = lab, shape = 21, size = 4.6, stroke = 0.9, color = ink_1, fill = NA) +
      geom_text(data = lab, aes(label = state_abbr), color = ink_1, size = 3.2, vjust = -1.3) +
      scale_x_continuous(expand = expansion(mult = 0.06)) +
      scale_y_continuous(expand = expansion(mult = 0.15)) +
      labs(title = "Residuals vs. fitted values",
           subtitle = "Points should scatter evenly around 0 with no curve or funnel",
           x = "Fitted log pay gap", y = "Residual (log points)",
           caption = str_wrap(paste0("Dashed line = loess smoother. Circled = most influential states (Cook's D): ",
                            paste(sprintf("%s %.2f", lab$state_abbr, lab$.cooksd), collapse = ", "), "."), 85)) +
      theme_bls()
  }, res = 96)
}


# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
