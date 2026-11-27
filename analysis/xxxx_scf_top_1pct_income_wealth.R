cat("\014") # Clear your console
rm(list = ls()) #clear your environment

########################## Load in header file ######################## #
setwd("~/git/of_dollars_and_data")
source(file.path(paste0(getwd(),"/header.R")))

########################## Load in Libraries ########################## #

library(scales)
library(Hmisc)
library(xtable)
library(tidyverse)

# Wide enough that logged tables don't wrap
options(width = 200)

########################## Parameters ################################# #

data_year   <- 2025
# The SCF asks about income for the PRIOR calendar year (2025 survey = 2024 income)
income_year <- data_year - 1

top_prob  <- 0.99   # "Top 1%"
next_prob <- 0.90   # Lower edge of the "Next 9%" bucket (90th-99th)

# Thresholds quoted in the viral tweet. Used only for the comparison in
# Section 1. NOTE: the income figure is CPS money income (no capital gains,
# top-coded), so it is NOT comparable to an SCF income percentile.
tweet_nw_threshold     <- 16460000
tweet_income_threshold <- 705000

# "Unusually high income" = income above SCF normal income (norminc) by more
# than this many dollars. A small buffer avoids flagging rounding noise.
unusual_buffer <- 1

college_level <- "College Degree"

# Level order for the SCF age and education classes (same as income script)
agecl_order <- c("<35", "35-44", "45-54", "55-64", "65-74", "75+")
edcl_order  <- c("No High School", "High School", "Some College", "College Degree")

# ---- Savings arithmetic (Section 7). ALL ASSUMPTIONS, not SCF data ----
# Real returns, end-of-year contributions, no taxes or fees on growth.
sav_years   <- c(20, 30, 40)
sav_returns <- c(0.04, 0.05, 0.06, 0.07)
sav_rates   <- c(0.20, 0.30, 0.40)   # Savings rate applied to the top-1% income line

# ---- Chart styling ----
income_color  <- chart_standard_color
wealth_color  <- "#E69F00"   # Placeholder second color. Swap for your house color.
bucket_colors <- c("Top 1%"     = chart_standard_color,
                   "Next 9%"    = "#8FA9C8",
                   "Bottom 90%" = "#D9D9D9")

########################## Output paths ############################### #

folder_name <- "xxxx_scf_top1_income_vs_wealth"
base_path   <- paste0(exportdir, folder_name)
out_path    <- paste0(base_path, "/", data_year)

dir.create(file.path(paste0(base_path)), showWarnings = FALSE)
dir.create(file.path(paste0(out_path)), showWarnings = FALSE)

log_path <- paste0(out_path, "/post_numbers_", data_year, ".txt")

########################## Load data ################################## #

scf_stack_all <- readRDS(paste0(localdir, "0003_scf_stack.Rds"))

stopifnot(data_year %in% scf_stack_all$year)

# ---- Column checks ----
# Required columns stop the script. Optional columns switch sections on/off.
req_cols       <- c("hh_id", "imp_id", "age", "income", "networth", "wgt",
                    "agecl", "edcl")
norminc_cols   <- c("norminc")
comp_cols      <- c(wageinc      = "Wages",
                    bussefarminc = "Business & farm",
                    intdivinc    = "Interest & dividends",
                    kginc        = "Capital gains",
                    ssretinc     = "Social Security & pensions",
                    transfothinc = "Transfers & other")
business_cols  <- c("bus")
# Inheritance is NOT in the summary extract as far as I know. If you add it
# to the stack build, name the columns like this (see Section 6 notes).
inherit_cols   <- c("inherit_any", "inherit_amt")

missing_req <- setdiff(req_cols, names(scf_stack_all))
if(length(missing_req) > 0){
  stop("Stack is missing required columns: ", paste(missing_req, collapse = ", "))
}

has_cols    <- function(cols){ all(cols %in% names(scf_stack_all)) }
has_norminc <- has_cols(norminc_cols)
has_comp    <- has_cols(names(comp_cols))
has_bus     <- has_cols(business_cols)
has_inherit <- has_cols(inherit_cols)

df <- scf_stack_all %>%
  filter(year == data_year) %>%
  select(any_of(c(req_cols, norminc_cols, names(comp_cols),
                  business_cols, inherit_cols))) %>%
  mutate(agecl = factor(as.character(agecl), levels = agecl_order),
         edcl  = factor(as.character(edcl),  levels = edcl_order)) %>%
  arrange(hh_id, imp_id) %>%
  # imp_id is a unique row ID in the stack, not the implicate number, so
  # number the implicates within each household.
  group_by(hh_id) %>%
  mutate(imp_num = row_number()) %>%
  ungroup()

stopifnot(!any(is.na(df$agecl)), !any(is.na(df$edcl)))

n_hh  <- n_distinct(df$hh_id)
n_imp <- nrow(df) / n_hh
stopifnot(n_imp == round(n_imp))

total_wgt <- sum(df$wgt)

source_string <- paste0("Source:  Survey of Consumer Finances, ", data_year,
                        " (OfDollarsAndData.com)")

note_string <- str_wrap(paste0("Note:  Calculations based on weighted data from ",
                               formatC(n_hh, digits = 0, format = "f",
                                       big.mark = ","),
                               " U.S. households. Income is for ", income_year, "."),
                        width = 85)

########################## Logging helpers ############################ #
# Same helpers as the income script. Every number for the post goes
# through these, so the log is one fact-check list.

if(file.exists(log_path)){ file.remove(log_path) }

log_line <- function(...){
  txt <- paste0(...)
  cat(txt, "\n", sep = "")
  cat(txt, "\n", sep = "", file = log_path, append = TRUE)
}

log_section <- function(title){
  log_line("")
  log_line(strrep("=", 78))
  log_line(title)
  log_line(strrep("=", 78))
}

log_sub <- function(title){
  log_line("")
  log_line("--- ", title, " ---")
}

log_value <- function(label, value){
  log_line(sprintf("  %-62s %s", label, value))
}

log_table <- function(tbl){
  walk(capture.output(print(as.data.frame(tbl), row.names = FALSE)),
       ~ log_line("  ", .x))
}

log_note <- function(...){
  log_line("  NOTE: ", ...)
}

########################## Formatting helpers ######################### #

fmt_dollar <- function(x){ format_as_dollar(x) }

fmt_short <- function(x){
  map_chr(x, function(v){
    if(is.na(v)) return("")
    if(abs(v) >= 10^6){
      paste0(ifelse(v < 0, "-$", "$"), formatC(abs(v)/10^6, format = "f", digits = 2), "M")
    } else {
      paste0(ifelse(v < 0, "-$", "$"), formatC(abs(v)/10^3, format = "f", digits = 0), "k")
    }
  })
}

fmt_pct <- function(x, digits = 1){
  paste0(formatC(100 * x, format = "f", digits = digits), "%")
}

fmt_count <- function(x, digits = 0){
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

fmt_ratio <- function(x, digits = 1){
  paste0(formatC(x, format = "f", digits = digits), "x")
}

# Format a long metric table where each row has its own type
fmt_metric <- function(type, value){
  map2_chr(type, value, function(t, v){
    if(is.na(v)) return("")
    switch(t,
           dollar = fmt_dollar(v),
           pct    = fmt_pct(v),
           count  = fmt_count(v),
           ratio  = fmt_ratio(v),
           num    = formatC(v, format = "f", digits = 1))
  })
}

########################## Stat helpers ############################### #
# Weights are applied across all implicates at once, as in the income
# script. A constant weight scale does not change quantiles or shares.

wtd_stat <- function(x, w, quantile_prob){
  if(quantile_prob == 0){
    as.numeric(wtd.mean(x, weights = w))
  } else {
    as.numeric(wtd.quantile(x, weights = w, probs = quantile_prob))
  }
}

# Weighted share of rows where cond is TRUE
wshare <- function(cond, w){
  ok <- !is.na(cond)
  sum(w[ok] * cond[ok]) / sum(w[ok])
}

# Sample households behind a subset: rows / implicates per household
sample_hh <- function(d){ nrow(d) / n_imp }

########################## Output helpers ############################# #

save_chart <- function(plot, file_path){
  ggsave(file_path, plot, width = 15, height = 12, units = "cm")
}

table_css <- '<style>
#myTable {
  border-collapse: collapse;
  width: auto;
  margin: 1em auto;
  border: 1px solid #ddd;
}
#myTable th, #myTable td {
  text-align: center;
  padding: 6px 12px;
}
#myTable th, #myTable tr:last-child {
  border-bottom: 1px solid #000;
}
#myTable tr:nth-child(even) {
  background-color: #dce6f1;
}
</style>'

write_html_table <- function(table_out, file_path){
  print(xtable(table_out),
        include.rownames = FALSE,
        type = "html",
        html.table.attributes = 'id="myTable"',
        comment = FALSE,
        file = file_path)
  cat("\n", table_css, "\n", sep = "", file = file_path, append = TRUE)
}

# ##################################################################### #
# LOG HEADER
# ##################################################################### #

log_section(paste0("TOP 1% BY INCOME VS. TOP 1% BY WEALTH - NUMBERS FOR THE POST (",
                   data_year, " SCF)"))
log_value("Run time", format(Sys.time(), "%Y-%m-%d %H:%M"))
log_value("Survey year", data_year)
log_value("Income year (SCF asks about the prior calendar year)", income_year)
log_value("Unweighted households (chart note)", fmt_count(n_hh))
log_value("Implicates per household", n_imp)
log_value("Optional columns: norminc", has_norminc)
log_value("Optional columns: income components", has_comp)
log_value("Optional columns: business equity (bus)", has_bus)
log_value("Optional columns: inheritance", has_inherit)

# ##################################################################### #
# SECTION 1: The two thresholds
# ##################################################################### #

log_section("1. TOP 1% THRESHOLDS: INCOME VS. NET WORTH")

inc_top  <- wtd_stat(df$income,   df$wgt, top_prob)
nw_top   <- wtd_stat(df$networth, df$wgt, top_prob)
inc_next <- wtd_stat(df$income,   df$wgt, next_prob)
nw_next  <- wtd_stat(df$networth, df$wgt, next_prob)

thresholds <- tibble(
  Measure         = c("Household income", "Net worth"),
  `Top 10% line`  = fmt_dollar(c(inc_next, nw_next)),
  `Top 1% line`   = fmt_dollar(c(inc_top, nw_top)),
  Short           = fmt_short(c(inc_top, nw_top)),
  `Tweet value`   = fmt_dollar(c(tweet_income_threshold, tweet_nw_threshold)),
  `SCF / tweet`   = fmt_ratio(c(inc_top / tweet_income_threshold,
                                nw_top  / tweet_nw_threshold), 2)
)

log_table(thresholds)
log_value("Net worth line / income line (SCF vs. SCF)", fmt_ratio(nw_top / inc_top))
log_value("Net worth line / income line (tweet: SCF vs. CPS)",
          fmt_ratio(tweet_nw_threshold / tweet_income_threshold))
log_note("Tweet income figure is CPS money income: no capital gains, top-coded. ",
         "The SCF line includes realized capital gains and oversamples the rich.")

# ---- Implicate spread: how much the threshold moves across implicates ----
by_imp <- df %>%
  group_by(imp_num) %>%
  summarise(income_99   = wtd_stat(income,   wgt, top_prob),
            networth_99 = wtd_stat(networth, wgt, top_prob),
            .groups     = "drop")

log_sub("Top 1% line by implicate (pooled value above uses all implicates)")
log_table(by_imp %>%
            transmute(Implicate = imp_num,
                      Income    = fmt_dollar(income_99),
                      `Net worth` = fmt_dollar(networth_99)))
log_value("Income line range across implicates",
          paste0(fmt_dollar(min(by_imp$income_99)), " - ", fmt_dollar(max(by_imp$income_99))))
log_value("Net worth line range across implicates",
          paste0(fmt_dollar(min(by_imp$networth_99)), " - ", fmt_dollar(max(by_imp$networth_99))))

write_html_table(tibble(Measure = c("Household Income", "Net Worth"),
                        `Top 10%` = format_as_dollar(c(inc_next, nw_next)),
                        `Top 1%`  = format_as_dollar(c(inc_top, nw_top))),
                 paste0(out_path, "/top1_thresholds_table_", data_year, ".html"))

# ---- Flag every row ----
bucket_levels <- c("Top 1%", "Next 9%", "Bottom 90%")

df <- df %>%
  mutate(top_inc    = income   >= inc_top,
         top_nw     = networth >= nw_top,
         inc_bucket = factor(case_when(income >= inc_top  ~ "Top 1%",
                                       income >= inc_next ~ "Next 9%",
                                       TRUE               ~ "Bottom 90%"),
                             levels = bucket_levels),
         nw_bucket  = factor(case_when(networth >= nw_top  ~ "Top 1%",
                                       networth >= nw_next ~ "Next 9%",
                                       TRUE                ~ "Bottom 90%"),
                             levels = bucket_levels),
         group      = case_when(top_inc & top_nw ~ "Both",
                                top_inc          ~ "Top 1% income only",
                                top_nw           ~ "Top 1% wealth only",
                                TRUE             ~ "Neither"))

log_value("Weighted share flagged top 1% income (should be ~1%)",
          fmt_pct(wshare(df$top_inc, df$wgt), 2))
log_value("Weighted share flagged top 1% net worth (should be ~1%)",
          fmt_pct(wshare(df$top_nw, df$wgt), 2))

# ##################################################################### #
# SECTION 2: Overlap - are they the same people?
# ##################################################################### #
# 2019 SCF benchmark (Fed FEDS Note, Bricker et al. 2020, Table C): 49% of
# top-1% wealth families were also top-1% income. Their definitions were
# "augmented", so expect a gap, not an exact match.

log_section("2. OVERLAP: HOW MANY ARE IN BOTH TOP 1%s?")

share_both     <- wshare(df$top_inc & df$top_nw, df$wgt)
share_top_inc  <- wshare(df$top_inc, df$wgt)
share_top_nw   <- wshare(df$top_nw,  df$wgt)

log_value("Share of ALL households in both top 1%s", fmt_pct(share_both, 2))
log_value("Of top 1% by income: share also top 1% by wealth",
          fmt_pct(share_both / share_top_inc))
log_value("Of top 1% by wealth: share also top 1% by income",
          fmt_pct(share_both / share_top_nw))

overlap_long <- bind_rows(
  df %>%
    filter(top_inc) %>%
    group_by(other_bucket = nw_bucket) %>%
    summarise(w = sum(wgt), n_rows = n(), .groups = "drop") %>%
    mutate(group = "Top 1% by Income\n(rank by wealth)"),
  df %>%
    filter(top_nw) %>%
    group_by(other_bucket = inc_bucket) %>%
    summarise(w = sum(wgt), n_rows = n(), .groups = "drop") %>%
    mutate(group = "Top 1% by Wealth\n(rank by income)")
) %>%
  group_by(group) %>%
  mutate(share     = w / sum(w),
         sample_hh = n_rows / n_imp) %>%
  ungroup() %>%
  complete(group, other_bucket, fill = list(share = 0, sample_hh = 0))

log_sub("Where each top 1% ranks on the other measure")
log_table(overlap_long %>%
            transmute(Group  = str_replace(group, "\n", " "),
                      `Other measure` = other_bucket,
                      Share  = fmt_pct(share),
                      `Sample HH` = fmt_count(sample_hh, 1)))

to_plot <- overlap_long %>%
  mutate(other_bucket = factor(other_bucket, levels = rev(bucket_levels)),
         label = ifelse(share >= 0.03, fmt_pct(share, 0), ""))

file_path <- paste0(out_path, "/top1_overlap_", data_year, ".jpeg")

plot <- ggplot(to_plot, aes(x = group, y = share, fill = other_bucket)) +
  geom_bar(stat = "identity", position = "stack") +
  geom_text(aes(label = label),
            position = position_stack(vjust = 0.5),
            col = "white",
            size = 3) +
  scale_fill_manual(values = bucket_colors, breaks = bucket_levels) +
  scale_y_continuous(label = percent_format(accuracy = 1)) +
  of_dollars_and_data_theme +
  theme(legend.title = element_blank(),
        legend.position = "bottom") +
  ggtitle(paste0("The Top 1% by Income and the Top 1%\nby Wealth Are Not the Same People\n",
                 data_year)) +
  labs(x = "", y = "Share of Group",
       caption = paste0(source_string, "\n", note_string))

save_chart(plot, file_path)

write_html_table(overlap_long %>%
                   transmute(Group = str_replace(group, "\n", " "),
                             `Rank on Other Measure` = as.character(other_bucket),
                             `Share of Group` = fmt_pct(share)),
                 paste0(out_path, "/top1_overlap_table_", data_year, ".html"))

# ##################################################################### #
# SECTION 3: Who are they? Group profiles
# ##################################################################### #

log_section("3. GROUP PROFILES")

metric_row <- function(metric, type, value){
  tibble(metric = metric, type = type, value = value)
}

profile_group <- function(d, label){
  rows <- list(
    metric_row("Share of all households",                "pct",    sum(d$wgt) / total_wgt),
    metric_row("Sample households (per implicate)",      "count",  sample_hh(d)),
    metric_row("Median age",                             "num",    wtd_stat(d$age, d$wgt, 0.5)),
    metric_row("Average age",                            "num",    wtd_stat(d$age, d$wgt, 0)),
    metric_row("Share under 45",                         "pct",    wshare(d$age < 45, d$wgt)),
    metric_row("Share 65+",                              "pct",    wshare(d$age >= 65, d$wgt)),
    metric_row(paste0("Share with ", college_level),     "pct",    wshare(d$edcl == college_level, d$wgt)),
    metric_row("Median income",                          "dollar", wtd_stat(d$income, d$wgt, 0.5)),
    metric_row("Median net worth",                       "dollar", wtd_stat(d$networth, d$wgt, 0.5)),
    metric_row("Median net worth / income",              "ratio",  wtd_stat(d$networth / pmax(d$income, 1), d$wgt, 0.5))
  )
  
  if(has_bus){
    rows <- c(rows, list(
      metric_row("Share with business equity",           "pct",    wshare(d$bus > 0, d$wgt)),
      metric_row("Business equity share of group net worth", "pct",
                 sum(d$bus * d$wgt) / sum(d$networth * d$wgt))
    ))
  }
  
  if(has_norminc){
    rows <- c(rows, list(
      metric_row("Income unusually HIGH vs. normal",     "pct",    wshare(d$income > d$norminc + unusual_buffer, d$wgt)),
      metric_row("Income unusually LOW vs. normal",      "pct",    wshare(d$income < d$norminc - unusual_buffer, d$wgt)),
      metric_row("Normal income below top 1% income line", "pct",  wshare(d$norminc < inc_top, d$wgt))
    ))
  }
  
  if(has_inherit){
    recip <- d %>% filter(inherit_any == 1)
    rows <- c(rows, list(
      metric_row("Ever received inheritance/gift",       "pct",    wshare(d$inherit_any == 1, d$wgt)),
      metric_row("Median amount (recipients, as reported)", "dollar",
                 if(nrow(recip) > 0){ wtd_stat(recip$inherit_amt, recip$wgt, 0.5) } else { NA_real_ })
    ))
  }
  
  bind_rows(rows) %>% mutate(group = label)
}

group_defs <- list(
  "All households"      = df,
  "Top 1% income"       = df %>% filter(top_inc),
  "Top 1% wealth"       = df %>% filter(top_nw),
  "Both"                = df %>% filter(group == "Both"),
  "Income only"         = df %>% filter(group == "Top 1% income only"),
  "Wealth only"         = df %>% filter(group == "Top 1% wealth only")
)

profiles <- imap_dfr(group_defs, ~ profile_group(.x, .y))

profile_wide <- profiles %>%
  mutate(display = fmt_metric(type, value),
         group   = factor(group, levels = names(group_defs)),
         metric  = factor(metric, levels = unique(metric))) %>%
  select(Metric = metric, group, display) %>%
  pivot_wider(names_from = group, values_from = display) %>%
  mutate(Metric = as.character(Metric))

log_table(profile_wide)
log_note("Sample households for 'Both', 'Income only', 'Wealth only' can be small. ",
         "Check them before quoting any row for those columns.")

if(has_norminc){
  log_sub("Normal income checks")
  log_value("All households: share with income == norminc (sanity: should be most)",
            fmt_pct(wshare(abs(df$income - df$norminc) <= unusual_buffer, df$wgt)))
  log_value("Top 1% line using NORMAL income instead of actual income",
            fmt_dollar(wtd_stat(df$norminc, df$wgt, top_prob)))
  log_note("VERIFY in the codebook how norminc is coded when income was normal ",
           "(expected: norminc = income).")
}

write_html_table(profile_wide %>%
                   select(Metric, `All households`, `Top 1% income`, `Top 1% wealth`),
                 paste0(out_path, "/top1_profile_table_", data_year, ".html"))

# ##################################################################### #
# SECTION 4: Age
# ##################################################################### #

log_section("4. AGE: WHEN DO PEOPLE REACH EACH TOP 1%?")

age_dist <- bind_rows(
  df %>% mutate(set = "All Households"),
  df %>% filter(top_inc) %>% mutate(set = "Top 1% by Income"),
  df %>% filter(top_nw)  %>% mutate(set = "Top 1% by Wealth")
) %>%
  group_by(set, agecl) %>%
  summarise(w = sum(wgt), n_rows = n(), .groups = "drop") %>%
  group_by(set) %>%
  mutate(share = w / sum(w)) %>%
  ungroup() %>%
  complete(set, agecl, fill = list(share = 0, n_rows = 0))

log_sub("Age distribution within each group")
log_table(age_dist %>%
            transmute(set, agecl, share = fmt_pct(share)) %>%
            pivot_wider(names_from = set, values_from = share) %>%
            rename(Age = agecl))

to_plot <- age_dist %>%
  filter(set != "All Households") %>%
  mutate(label = fmt_pct(share, 0))

file_path <- paste0(out_path, "/top1_age_distribution_", data_year, ".jpeg")

plot <- ggplot(to_plot, aes(x = agecl, y = share, fill = set)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_text(aes(label = label, col = set),
            position = position_dodge(width = 0.9),
            vjust = -0.3,
            size = 2.5,
            show.legend = FALSE) +
  scale_fill_manual(values = c("Top 1% by Income" = income_color,
                               "Top 1% by Wealth" = wealth_color)) +
  scale_color_manual(values = c("Top 1% by Income" = income_color,
                                "Top 1% by Wealth" = wealth_color)) +
  scale_y_continuous(label = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.08))) +
  of_dollars_and_data_theme +
  theme(legend.title = element_blank(),
        legend.position = "bottom") +
  ggtitle(paste0("Age of the Top 1% by Income\nvs. the Top 1% by Wealth, ", data_year)) +
  labs(x = "Age", y = "Share of Group",
       caption = paste0(source_string, "\n", note_string))

save_chart(plot, file_path)

# ---- Top 1% lines by age, for both measures ----
age_lines <- df %>%
  group_by(agecl) %>%
  summarise(income_99   = wtd_stat(income,   wgt, top_prob),
            networth_99 = wtd_stat(networth, wgt, top_prob),
            n_hh        = n_distinct(hh_id),
            .groups     = "drop") %>%
  left_join(df %>%
              group_by(agecl) %>%
              mutate(t_inc = wtd_stat(income,   wgt, top_prob),
                     t_nw  = wtd_stat(networth, wgt, top_prob)) %>%
              summarise(inc_above = sum(income   >= t_inc) / n_imp,
                        nw_above  = sum(networth >= t_nw)  / n_imp,
                        .groups   = "drop"),
            by = "agecl")

log_sub("Top 1% line by age group (within-age percentiles)")
log_table(age_lines %>%
            transmute(Age = agecl,
                      `Top 1% income`    = fmt_dollar(income_99),
                      `Top 1% net worth` = fmt_dollar(networth_99),
                      `NW / income`      = fmt_ratio(networth_99 / income_99),
                      `Sample HH`        = fmt_count(n_hh),
                      `HH above (inc)`   = fmt_count(inc_above, 1),
                      `HH above (NW)`    = fmt_count(nw_above, 1)))

write_html_table(age_lines %>%
                   transmute(Age = as.character(agecl),
                             `Top 1% Income`    = format_as_dollar(income_99),
                             `Top 1% Net Worth` = format_as_dollar(networth_99)),
                 paste0(out_path, "/top1_by_age_table_", data_year, ".html"))

# ##################################################################### #
# SECTION 5: Where the income comes from
# ##################################################################### #

log_section("5. INCOME SOURCES: TOP 1% BY INCOME VS. BY WEALTH")

if(has_comp){
  
  comp_shares <- function(d, label){
    tot <- sum(d$income * d$wgt)
    map_dfr(names(comp_cols), function(cc){
      tibble(component = comp_cols[[cc]],
             share     = sum(d[[cc]] * d$wgt) / tot)
    }) %>%
      mutate(set      = label,
             residual = 1 - sum(share))
  }
  
  comp <- bind_rows(comp_shares(df,                          "All Households"),
                    comp_shares(df %>% filter(top_inc),      "Top 1% by Income"),
                    comp_shares(df %>% filter(top_nw),       "Top 1% by Wealth"))
  
  log_table(comp %>%
              transmute(set, component, share = fmt_pct(share)) %>%
              pivot_wider(names_from = set, values_from = share) %>%
              rename(Source = component))
  
  log_sub("Components vs. total income (residual should be ~0%)")
  log_table(comp %>% distinct(set, residual) %>%
              transmute(Group = set, Residual = fmt_pct(residual, 2)))
  
  to_plot <- comp %>%
    mutate(component = factor(component, levels = rev(unname(comp_cols))),
           set       = factor(set, levels = c("All Households",
                                              "Top 1% by Income",
                                              "Top 1% by Wealth")),
           label     = ifelse(abs(share) >= 0.04, fmt_pct(share, 0), ""))
  
  file_path <- paste0(out_path, "/top1_income_sources_", data_year, ".jpeg")
  
  plot <- ggplot(to_plot, aes(x = set, y = share, fill = component)) +
    geom_bar(stat = "identity", position = "stack") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              col = "white",
              size = 2.5) +
    scale_fill_brewer(palette = "Blues", direction = -1) +
    scale_y_continuous(label = percent_format(accuracy = 1)) +
    of_dollars_and_data_theme +
    theme(legend.title = element_blank(),
          legend.position = "right") +
    ggtitle(paste0("Share of Income by Source, ", income_year)) +
    labs(x = "", y = "Share of Group Income",
         caption = paste0(source_string, "\n", note_string))
  
  save_chart(plot, file_path)
  
  write_html_table(comp %>%
                     transmute(set, component, share = fmt_pct(share)) %>%
                     pivot_wider(names_from = set, values_from = share) %>%
                     rename(`Income Source` = component),
                   paste0(out_path, "/top1_income_sources_table_", data_year, ".html"))
} else {
  log_note("Income component columns not in the stack - section skipped. Needed: ",
           paste(names(comp_cols), collapse = ", "))
}

# ##################################################################### #
# SECTION 6: Inheritance
# ##################################################################### #
# The profile table (Section 3) already shows receipt rates when the
# inheritance columns exist. This section only reports what is missing.
#
# To add inheritance to the stack, build two columns from the FULL public
# dataset (not the summary extract) and merge on hh_id / implicate:
#   inherit_any : 1 if the household ever received an inheritance or
#                 substantial gift / trust, else 0
#   inherit_amt : sum of reported amounts received
# Candidate variables: the X58xx inheritance block (ever received, up to
# three amounts and years, expected future inheritance). VERIFY the exact
# X-codes in the 2025 codebook before using - I did not confirm them.
# Amounts are reported in dollars at receipt, so convert to real dollars
# before capitalizing.

log_section("6. INHERITANCE")

if(has_inherit){
  log_note("Inheritance columns found. Receipt rates are in the Section 3 profile table.")
} else {
  log_note("Inheritance columns not in the stack. Section 3 rows for inheritance skipped.")
  candidates <- grep("inher|gift|trust|^x58", names(scf_stack_all),
                     value = TRUE, ignore.case = TRUE)
  log_value("Stack columns that look related",
            ifelse(length(candidates) == 0, "(none)", paste(candidates, collapse = ", ")))
}

# ##################################################################### #
# SECTION 7: Can you save your way to top 1% wealth?
# ##################################################################### #
# Pure arithmetic. Everything here is an ASSUMPTION, not SCF data.

log_section("7. SAVINGS ARITHMETIC (ASSUMPTIONS, NOT SCF DATA)")

# Annual saving needed to reach a target: PMT = FV * r / ((1 + r)^n - 1)
pmt_needed <- function(fv, r, n){ fv * r / ((1 + r)^n - 1) }

# Value after n years of saving pmt per year
fv_of <- function(pmt, r, n){ pmt * ((1 + r)^n - 1) / r }

log_sub(paste0("Annual saving needed to reach the top 1% net worth line (",
               fmt_dollar(nw_top), ")"))

need_tbl <- expand_grid(years = sav_years, r = sav_returns) %>%
  mutate(pmt = pmt_needed(nw_top, r, years))

log_table(need_tbl %>%
            transmute(Years = years,
                      r     = paste0(formatC(100 * r, format = "f", digits = 0), "% real"),
                      pmt   = fmt_dollar(pmt)) %>%
            pivot_wider(names_from = r, values_from = pmt))

log_sub(paste0("Ending wealth if a household at the top 1% income line (",
               fmt_dollar(inc_top), ") saves X% of gross income"))

fv_tbl <- expand_grid(rate = sav_rates, years = sav_years, r = sav_returns) %>%
  mutate(fv = fv_of(rate * inc_top, r, years),
         hits_line = fv >= nw_top)

log_table(fv_tbl %>%
            transmute(`Save %` = fmt_pct(rate, 0),
                      Years    = years,
                      r        = paste0(formatC(100 * r, format = "f", digits = 0), "% real"),
                      value    = paste0(fmt_short(fv), ifelse(hits_line, " *", ""))) %>%
            pivot_wider(names_from = r, values_from = value))
log_note("* = reaches today's top 1% net worth line. Holds income flat in real terms ",
         "and ignores taxes on returns. The line itself will move over time.")

# ##################################################################### #
# SECTION 8: Sanity checks
# ##################################################################### #

log_section("8. SANITY CHECKS")

log_value("Weighted median income (Fed published 2025: $82,200)",
          fmt_dollar(wtd_stat(df$income, df$wgt, 0.5)))
log_value("Weighted median net worth (Fed published 2025: $215,900)",
          fmt_dollar(wtd_stat(df$networth, df$wgt, 0.5)))
log_value("Sample households in top 1% income (per implicate)",
          fmt_count(sample_hh(df %>% filter(top_inc)), 1))
log_value("Sample households in top 1% net worth (per implicate)",
          fmt_count(sample_hh(df %>% filter(top_nw)), 1))
log_value("Output folder", out_path)
log_value("Log file", log_path)
log_note("External numbers are NOT in this log (lifetime odds of reaching the ",
         "top 1%, IRS persistence rates, historical inheritance shares). Source those separately.")

# ############################  End  ################################## #