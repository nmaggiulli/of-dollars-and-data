cat("\014") # Clear your console
rm(list = ls()) # clear your environment

########################## Load in header file ######################## #
setwd("~/git/of_dollars_and_data")
source(file.path(paste0(getwd(), "/header.R")))

########################## Load in Libraries ########################## #

library(scales)
library(lubridate)
library(stringr)
library(Hmisc)
library(grid)
library(gtable)
library(tidyverse)

# ##################################################################### #
# ABOVE THE LINE: THE 2025 SCF & AMERICA'S $30M+ HOUSEHOLDS
#
# Curated 12-chart build for the Wealth.com whitepaper (6 Main Body +
# 6 Appendix), styled to the Wealth.com deep-teal & aqua palette.
# Supporting stats remain in the console .txt log.
#
# Tiers, assigned within each year:
#   $30M+            net worth >= exemption_married ($30M)
#   Rest of top 1%   99th percentile up to $30M
#   Next 9%          90th-99th percentile
#   Bottom 90%
#
# Charts generated:
#   MAIN BODY (6):
#     01_households_above_exemption_amounts.jpeg
#     02_asset_mix_by_tier.jpeg
#     04_unrealized_gains_by_tier.jpeg
#     05_giving_share_of_nw.jpeg
#     05_trusts_by_tier.jpeg
#     06_exemption_projection.jpeg
#
#   APPENDIX (6):
#     03_older_share_by_tier.jpeg           ($30M+ vs. Next 9%)
#     03_30m_asset_mix_by_age.jpeg
#     04_top_tier_gains_by_age.jpeg         ($30M+ vs. Next 9%)
#     05_bequest_expect_by_tier.jpeg
#     05_uses_professionals_over_time.jpeg  ($30M+, Next 9%, Bottom 90%)
#     06_households_above_near_exemption.jpeg
#
# ON THE WEIGHTS: wgt is a population weight. sum(wgt) is a household count.
# Never divide by n_distinct(imp_id) - imp_id is a record id, not 1-5.
# Unweighted respondent counts are n_distinct(hh_id).
# ##################################################################### #

########################## Parameters ################################# #

data_year   <- 2025
prior_year  <- 2022
dollar_year <- 2025   # dollar basis of 0003_scf_stack.Rds

baseline_year <- 1989
compare_years <- c(1989, 2007)

# Toggle for the Living Legacy dark-teal footer strip (set FALSE to revert)
use_dark_footer <- TRUE

# Federal estate/gift exemption under OBBBA, per person / married couple.
# Set in 2026 dollars and indexed to inflation from there.
exemption_single  <- 15 * 10^6
exemption_married <- 30 * 10^6

# "Near the line" = within this fraction below it (0.5 -> 50%-100% of line)
near_band <- 0.5

# Illustrative projection: real annual growth rates and horizon.
growth_rates     <- c(0.02, 0.04, 0.06)
projection_years <- 10

older_age  <- 70    # "transfer window" cutoff (age of the household head)
min_cell_n <- 30    # suppress any cell built on fewer respondents

# ---- Wealth.com Palette (2026 Living Legacy Report) ----------------- #
wealth_dark      <- "#143C3F"  # Primary deep pine-teal
wealth_mid_dark  <- "#246367"  # Dark teal
wealth_mid       <- "#2E7D7F"  # Medium teal
wealth_aqua_line <- "#56B4B0"  # Crisp aqua (legible for lines & end labels)
wealth_aqua      <- "#75D2CE"  # Signature Wealth.com mint/aqua fill
wealth_aqua_pale <- "#BBE7E5"  # Pale aqua
wealth_gray_line <- "#95A3A4"  # Cool slate-gray (legible for lines & labels)
wealth_gray      <- "#C2CCCC"  # Light cool slate-gray (prior year / baseline)

# Lightweight theme layer on top of of_dollars_and_data_theme
wealth_theme <- of_dollars_and_data_theme +
  theme(plot.title            = element_text(colour = wealth_dark),
        axis.title            = element_text(colour = wealth_dark),
        axis.text             = element_text(colour = "#2A3B3C"),
        axis.line             = element_line(colour = wealth_dark),
        axis.ticks            = element_line(colour = wealth_dark),
        plot.caption          = element_text(colour = "#4D5D5E", size = 8,
                                             hjust = 0,
                                             margin = margin(t = 6, b = 4, l = 4)),
        plot.caption.position = "plot")

# Tier colors: bottom 90% cool slate, next 9% aqua, rest of top 1% mid
# teal, $30M+ deep Wealth.com teal
tier_levels <- c("Bottom 90%", "Next 9%", "Rest of top 1%", "$30M+")
tier_colors <- setNames(c(wealth_gray_line, wealth_aqua_line,
                          wealth_mid, wealth_dark),
                        tier_levels)

top_tiers      <- c("Rest of top 1%", "$30M+")
upper_tiers    <- c("Next 9%", top_tiers)
compare_tiers  <- c("Next 9%", "$30M+")                # Option A robust comparator
pro_tiers_plot <- c("Bottom 90%", "Next 9%", "$30M+")  # Option A clean 3-line plot

prior_year_color <- wealth_gray

period_fill_scale <- function(){
  scale_fill_manual(values = setNames(c(prior_year_color, wealth_dark),
                                      c(as.character(prior_year),
                                        as.character(data_year))))
}

# Asset-mix components (sum to SCF `asset`)
mix_levels <- c("Private business", "Stocks & funds", "Retirement accounts",
                "Primary residence", "Other real estate", "Cash & bonds",
                "Trusts & managed", "Other")
mix_colors <- setNames(c(wealth_dark, wealth_mid_dark, "#439396",
                         wealth_aqua, wealth_aqua_pale, "#DCE2E2",
                         "#8A999A", "#4D595A"),
                       mix_levels)
mix_light_fills <- c("Primary residence", "Other real estate", "Cash & bonds")

caption_wrap     <- 88
label_size_small <- 2.4
label_size       <- 3.0

########################## Output paths ############################### #

folder_name <- "_fl/0022_wealth_com_scf_30m"
base_path   <- paste0(exportdir, folder_name)
out_path    <- paste0(base_path, "/", data_year)

dir.create(file.path(paste0(base_path)), showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(paste0(out_path)), showWarnings = FALSE, recursive = TRUE)

########################## Console log ################################ #

while(sink.number() > 0) sink()
globalCallingHandlers(NULL)

log_file <- paste0(out_path, "/", basename(folder_name), "_", data_year, "_log.txt")
log_con  <- file(log_file, open = "wt")
sink(log_con, split = TRUE)

log_condition <- function(prefix){
  function(cond){
    cat(prefix, sub("\n$", "", conditionMessage(cond)), "\n",
        sep = "", file = log_con)
  }
}

globalCallingHandlers(message = log_condition(""),
                      warning = log_condition("Warning: "),
                      error   = log_condition("Error: "))

cat("Run started: ", format(Sys.time()), "\n",
    "data_year = ", data_year, ", prior_year = ", prior_year,
    ", dollar_year = ", dollar_year, "\n\n", sep = "")

########################## Start Program Here ######################### #

scf_stack <- readRDS(paste0(localdir, "0003_scf_stack.Rds"))

stopifnot(data_year %in% scf_stack$year,
          prior_year %in% scf_stack$year)

has_vars <- function(v){ all(v %in% names(scf_stack)) }

core_vars <- c("year", "hh_id", "imp_id", "wgt", "networth", "asset", "debt",
               "income", "age", "married", "edcl", "inheritance",
               "bus", "stocks", "nmmf", "retqliq", "houses", "oresre",
               "nnresre", "liq", "cds", "bond", "savbnd", "othma")

missing_core <- setdiff(core_vars, names(scf_stack))
if(length(missing_core) > 0){
  stop("Core variables missing from 0003_scf_stack.Rds: ",
       paste(missing_core, collapse = ", "))
}

kg_vars       <- c("kgtotal", "kgbus", "kghouse", "kgore", "kgstmf")
later_vars    <- c(kg_vars, "inh_expect", "inh_amt", "bequest_expect",
                   "charity_500", "charity_amt", "trusts", "has_trust",
                   "ifinpro", "ifinplan")
present_later <- intersect(later_vars, names(scf_stack))

message("Later-build variables found: ",
        ifelse(length(present_later) == 0, "none",
               paste(present_later, collapse = ", ")))
message("Not yet in stack (those pieces will be skipped): ",
        paste(setdiff(later_vars, present_later), collapse = ", "))

df <- scf_stack %>%
  select(all_of(c(core_vars, present_later))) %>%
  arrange(year, hh_id, imp_id)

all_years   <- sort(unique(df$year))
year_min    <- min(all_years)
year_max    <- max(all_years)
year_breaks <- sort(seq(year_max, year_min, by = -3))

# ---- Tiers, assigned within each year -------------------------------- #
df <- df %>%
  group_by(year) %>%
  mutate(nw_p90  = wtd.quantile(networth, weights = wgt, probs = 0.90),
         nw_p99  = wtd.quantile(networth, weights = wgt, probs = 0.99),
         inc_p90 = wtd.quantile(income,   weights = wgt, probs = 0.90),
         inc_p99 = wtd.quantile(income,   weights = wgt, probs = 0.99)) %>%
  ungroup() %>%
  mutate(tier = factor(case_when(networth >= exemption_married ~ "$30M+",
                                 networth >= nw_p99 ~ "Rest of top 1%",
                                 networth >= nw_p90 ~ "Next 9%",
                                 TRUE               ~ "Bottom 90%"),
                       levels = tier_levels),
         top1           = networth >= nw_p99,
         top1_income    = income >= inc_p99,
         top10_income   = income >= inc_p90,
         over_30m       = networth >= exemption_married,
         older          = age >= older_age,
         married_flag   = married == 1,
         college        = if(is.factor(edcl)) as.integer(edcl) == nlevels(edcl) else edcl == 4,
         business_owner = bus > 0,
         inherited      = inheritance == 1,
         exempt_line    = ifelse(married_flag, exemption_married, exemption_single),
         above_line     = networth >= exempt_line,
         near_line      = networth >= near_band * exempt_line &
           networth <  exempt_line,
         # Asset-mix buckets
         mix_business   = bus,
         mix_stocks     = stocks + nmmf,
         mix_retirement = retqliq,
         mix_home       = houses,
         mix_other_re   = oresre + nnresre,
         mix_cash       = liq + cds + bond + savbnd,
         mix_trusts     = othma,
         mix_other      = asset - (mix_business + mix_stocks + mix_retirement +
                                     mix_home + mix_other_re + mix_cash +
                                     mix_trusts))

df_year  <- df %>% filter(year == data_year)
df_prior <- df %>% filter(year == prior_year)

n_hh <- n_distinct(df_year$hh_id)

source_brand      <- "(Wealth.com / The Compound Insights)"
source_string     <- paste0("Source: ", data_year, " SCF ", source_brand)
source_string_2yr <- paste0("Source: ", prior_year, " & ", data_year, " SCF ", source_brand)

########################## Helper Functions ########################### #

wtd_share <- function(condition, weights){
  as.numeric(wtd.mean(as.numeric(condition), weights = weights))
}

wtd_median <- function(x, weights){
  as.numeric(wtd.quantile(x, weights = weights, probs = 0.5))
}

agg_ratio <- function(num, den, weights){
  sum(weights * num, na.rm = TRUE) / sum(weights * den, na.rm = TRUE)
}

make_pct_labels <- function(values, digits = 0){
  ifelse(is.na(values), "n/a",
         paste0(formatC(100 * values, format = "f", digits = digits), "%"))
}

dollar_short <- function(x){
  sgn <- ifelse(!is.na(x) & x < 0, "-", "")
  ax  <- abs(x)
  ifelse(is.na(x), "n/a",
         ifelse(ax >= 10^12,
                paste0(sgn, "$", formatC(ax/10^12, format = "f", digits = 1), "T"),
                ifelse(ax >= 10^9,
                       paste0(sgn, "$", formatC(ax/10^9, format = "f", digits = 1), "B"),
                       ifelse(ax >= 10^6,
                              paste0(sgn, "$", formatC(ax/10^6, format = "f", digits = 1), "M"),
                              paste0(sgn, "$", formatC(ax/10^3, format = "f", digits = 0), "k")))))
}

make_round_count <- function(values){
  ifelse(abs(values) >= 10^6,
         paste0(formatC(values/10^6, format = "f", digits = 1), "M"),
         paste0(formatC(round(values/10^3), format = "d", big.mark = ","), "k"))
}

footer_font <- of_dollars_and_data_theme$plot.title$family
if(is.null(footer_font) || !nzchar(footer_font)) footer_font <- "Libre Baskerville"

add_wealth_footer <- function(plot, source_text, bar_height_cm = 0.72){
  g   <- ggplotGrob(plot)
  g   <- gtable_add_rows(g, heights = unit(bar_height_cm, "cm"), pos = -1)
  bg  <- rectGrob(gp = gpar(fill = wealth_dark, col = NA))
  txt <- textGrob(source_text,
                  x    = unit(0.32, "cm"),
                  y    = unit(0.5, "npc"),
                  just = c("left", "center"),
                  gp   = gpar(col = "white", fontsize = 8,
                              fontfamily = footer_font))
  nr <- nrow(g)
  nc <- ncol(g)
  g  <- gtable_add_grob(g, bg,  t = nr, l = 1, r = nc, name = "footer_bg")
  g  <- gtable_add_grob(g, txt, t = nr, l = 1, r = nc, name = "footer_txt")
  g
}

save_chart <- function(plot, file_path, src = source_string){
  if(use_dark_footer){
    out_grob <- add_wealth_footer(plot, src)
    ggsave(file_path, plot = out_grob, width = 15, height = 12, units = "cm")
  } else {
    existing_note <- plot$labels$caption
    full_cap <- if(!is.null(existing_note) && nzchar(existing_note)){
      paste0(src, "\n", existing_note)
    } else {
      src
    }
    ggsave(file_path, plot = plot + labs(caption = full_cap),
           width = 15, height = 12, units = "cm")
  }
}

period_factor <- function(year_vector){
  factor(as.character(year_vector),
         levels = c(as.character(prior_year), as.character(data_year)))
}

spread_labels <- function(y, min_gap){
  if(length(y) <= 1) return(y)
  ord <- order(y)
  ys  <- y[ord]
  for(iter in 1:25){
    moved <- FALSE
    for(i in seq_len(length(ys) - 1)){
      gap <- ys[i + 1] - ys[i]
      if(gap < min_gap){
        shift     <- (min_gap - gap) / 2
        ys[i]     <- ys[i] - shift
        ys[i + 1] <- ys[i + 1] + shift
        moved     <- TRUE
      }
    }
    if(!moved) break
  }
  out <- numeric(length(y))
  out[ord] <- ys
  out
}

thin_log <- tibble()

suppress_thin <- function(tbl, value_cols, label){
  thin <- tbl %>% filter(n_unw < min_cell_n)
  if(nrow(thin) > 0){
    message("Suppressed ", nrow(thin), " thin cell(s) in: ", label)
    thin_log <<- bind_rows(thin_log,
                           thin %>%
                             mutate(across(everything(), as.character)) %>%
                             mutate(table = label))
  }
  tbl %>%
    mutate(across(all_of(value_cols), ~ ifelse(n_unw < min_cell_n, NA, .x)))
}

asset_mix <- function(d, ...){
  d %>%
    group_by(...) %>%
    summarise(n_unw = n_distinct(hh_id),
              `Private business`    = agg_ratio(mix_business,   asset, wgt),
              `Stocks & funds`      = agg_ratio(mix_stocks,     asset, wgt),
              `Retirement accounts` = agg_ratio(mix_retirement, asset, wgt),
              `Primary residence`   = agg_ratio(mix_home,       asset, wgt),
              `Other real estate`   = agg_ratio(mix_other_re,   asset, wgt),
              `Cash & bonds`        = agg_ratio(mix_cash,       asset, wgt),
              `Trusts & managed`    = agg_ratio(mix_trusts,     asset, wgt),
              Other                 = agg_ratio(mix_other,      asset, wgt),
              .groups = "drop") %>%
    pivot_longer(cols = all_of(mix_levels), names_to = "component",
                 values_to = "share") %>%
    mutate(component = factor(component, levels = rev(mix_levels)))
}

line_with_end_labels <- function(data, y_var, col_var, label_fun, colors,
                                 title, y_lab, file_name,
                                 y_scale = percent_format(accuracy = 1),
                                 note = NULL){
  valid_data <- data %>% filter(!is.na(.data[[y_var]]))
  yr_min     <- min(valid_data$year)
  yr_max     <- max(valid_data$year)
  x_breaks   <- year_breaks[year_breaks >= yr_min & year_breaks <= yr_max]
  
  src_ts <- paste0("Source: ", yr_min, "-", yr_max, " SCF ", source_brand)
  
  y_range <- diff(range(valid_data[[y_var]], na.rm = TRUE))
  min_gap <- if(y_range > 0) 0.055 * y_range else 0
  
  end_labels <- valid_data %>%
    filter(year == yr_max) %>%
    mutate(label = paste0(label_fun(.data[[y_var]]), " (", .data[[col_var]], ")"),
           y_pos = spread_labels(.data[[y_var]], min_gap))
  
  plot <- ggplot(data, aes(x = year, y = .data[[y_var]],
                           col = .data[[col_var]])) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.1) +
    geom_text(data = end_labels,
              aes(x = year, y = y_pos, label = label),
              hjust = -0.1, vjust = 0.4, size = label_size_small,
              show.legend = FALSE) +
    scale_y_continuous(label = y_scale,
                       expand = expansion(mult = c(0.06, 0.12))) +
    scale_x_continuous(breaks = x_breaks,
                       expand = expansion(mult = c(0.04, 0.30))) +
    scale_color_manual(values = colors) +
    wealth_theme +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none") +
    ggtitle(title) +
    labs(x = "Year", y = y_lab, caption = note)
  
  save_chart(plot, paste0(out_path, "/", file_name), src = src_ts)
}

# ##################################################################### #
# SECTION 1: Who sits above the line
# ##################################################################### #

# ---- 1a: entry thresholds (log only) -------------------------------- #
thresholds <- df %>%
  group_by(year) %>%
  summarise(nw_p90  = first(nw_p90),
            nw_p99  = first(nw_p99),
            inc_p90 = first(inc_p90),
            inc_p99 = first(inc_p99),
            .groups = "drop")

print("Top 1% and top 10% entry thresholds by year:")
print(thresholds %>%
        mutate(across(-year, dollar_short)) %>%
        as.data.frame())

# ---- 1b: households above exemption amounts [MAIN #1] --------------- #
exempt_counts <- map_dfr(c(exemption_single, exemption_married), function(th){
  df %>%
    group_by(year) %>%
    summarise(households = sum(wgt[networth >= th]),
              n_unw      = n_distinct(hh_id[networth >= th]),
              share      = wtd_share(networth >= th, wgt),
              .groups = "drop") %>%
    mutate(threshold = paste0("$", th/10^6, "M+"))
}) %>%
  mutate(threshold = factor(threshold,
                            levels = paste0("$", c(exemption_single,
                                                   exemption_married)/10^6, "M+")))

print("Households above the exemption amounts by year:")
print(exempt_counts %>%
        transmute(Year = as.character(year), threshold,
                  display = paste0(make_round_count(households), " (",
                                   make_pct_labels(share, 2), ")")) %>%
        pivot_wider(names_from = threshold, values_from = display) %>%
        as.data.frame())

print("Unweighted households behind the exemption-count lines:")
print(exempt_counts %>%
        group_by(threshold) %>%
        summarise(min_n = min(n_unw),
                  n_latest = n_unw[year == data_year], .groups = "drop") %>%
        as.data.frame())

line_with_end_labels(
  exempt_counts, "households", "threshold", make_round_count,
  setNames(c(wealth_aqua_line, wealth_dark), levels(exempt_counts$threshold)),
  paste0("Total Households Above the Revised\n",
         "Estate Tax Exemption Amounts"),
  "Total U.S. Households",
  "01_households_above_exemption_amounts.jpeg",
  y_scale = comma,
  note = paste0("Note: Net worth in real ", dollar_year, " dollars."))

# ---- 1c: wealth vs. income overlap (log only) ----------------------- #
overlap <- df %>%
  filter(tier %in% top_tiers, year %in% c(prior_year, data_year)) %>%
  group_by(year, tier) %>%
  summarise(n_unw           = n_distinct(hh_id),
            in_top1_income  = wtd_share(top1_income,  wgt),
            in_top10_income = wtd_share(top10_income, wgt),
            .groups = "drop") %>%
  suppress_thin(c("in_top1_income", "in_top10_income"), "1c overlap")

print("Share of each top tier (by WEALTH) who are also top earners:")
print(overlap %>%
        mutate(across(c(in_top1_income, in_top10_income), make_pct_labels)) %>%
        as.data.frame())

# ---- 1d: demographics by tier (log only) ---------------------------- #
demographics <- df %>%
  filter(year %in% c(prior_year, data_year)) %>%
  group_by(year, tier) %>%
  summarise(n_unw           = n_distinct(hh_id),
            households      = sum(wgt),
            median_nw       = wtd_median(networth, wgt),
            median_income   = wtd_median(income, wgt),
            median_age      = wtd_median(age, wgt),
            share_older     = wtd_share(older, wgt),
            share_married   = wtd_share(married_flag, wgt),
            share_college   = wtd_share(college, wgt),
            share_business  = wtd_share(business_owner, wgt),
            share_inherited = wtd_share(inherited, wgt),
            .groups = "drop") %>%
  suppress_thin(c("households", "median_nw", "median_income", "median_age",
                  "share_older", "share_married", "share_college",
                  "share_business", "share_inherited"), "1d demographics")

print("Demographics by tier, prior vs. data year:")
print(demographics %>%
        arrange(desc(year), desc(tier)) %>%
        transmute(Year = as.character(year),
                  Tier = as.character(tier),
                  Households     = make_round_count(households),
                  Median_NW      = dollar_short(median_nw),
                  Median_Income  = dollar_short(median_income),
                  Median_Age     = formatC(median_age, format = "f", digits = 0),
                  Age_70_Plus    = make_pct_labels(share_older),
                  Married        = make_pct_labels(share_married),
                  College        = make_pct_labels(share_college),
                  Owns_Business  = make_pct_labels(share_business),
                  Ever_Inherited = make_pct_labels(share_inherited),
                  Respondents    = formatC(n_unw, format = "d", big.mark = ",")) %>%
        as.data.frame())

# ##################################################################### #
# SECTION 2: The balance sheet
# ##################################################################### #

# ---- 2a: asset mix by tier, data year [MAIN #2] --------------------- #
mix_tier <- asset_mix(df_year, tier)

print(paste0("Asset mix by tier (% of total assets), ", data_year, ":"))
print(mix_tier %>%
        mutate(component = factor(component, levels = mix_levels)) %>%
        arrange(component) %>%
        transmute(tier, component, share = make_pct_labels(share, 1)) %>%
        pivot_wider(names_from = tier, values_from = share) %>%
        rename(Component = component) %>%
        as.data.frame())

text_labels <- mix_tier %>%
  group_by(tier) %>%
  arrange(desc(component)) %>%
  mutate(pos     = cumsum(share) - share / 2,
         txt_col = ifelse(as.character(component) %in% mix_light_fills,
                          wealth_dark, "white")) %>%
  ungroup() %>%
  filter(share >= 0.05)

plot <- ggplot(mix_tier, aes(x = tier, y = share, fill = component)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(data = text_labels,
            aes(x = tier, y = pos, label = make_pct_labels(share)),
            col = text_labels$txt_col, size = label_size_small) +
  scale_fill_manual(values = mix_colors, breaks = mix_levels) +
  scale_y_continuous(label = percent_format(accuracy = 1)) +
  wealth_theme +
  theme(legend.title = element_blank(),
        legend.position = "right",
        legend.text = element_text(size = 7)) +
  ggtitle(paste0("Private Businesses Dominate Above $30M\n",
                 "Share of Total Assets by Tier, ", data_year)) +
  labs(x = NULL, y = "Share of Total Assets")

save_chart(plot, paste0(out_path, "/02_asset_mix_by_tier.jpeg"), src = source_string)

# ---- 2b: business ownership & concentration (log only) -------------- #
business <- df %>%
  filter(year %in% c(prior_year, data_year)) %>%
  group_by(year, tier) %>%
  summarise(n_unw         = n_distinct(hh_id),
            owns_business = wtd_share(business_owner, wgt),
            bus_share_nw  = agg_ratio(bus, networth, wgt),
            bus_half_plus = wtd_share(networth > 0 & bus >= 0.5 * networth, wgt),
            .groups = "drop") %>%
  suppress_thin(c("owns_business", "bus_share_nw", "bus_half_plus"),
                "2b business")

print("Business ownership and concentration by tier:")
print(business %>%
        arrange(desc(year), desc(tier)) %>%
        transmute(Year = as.character(year),
                  Tier = as.character(tier),
                  Owns_Business       = make_pct_labels(owns_business),
                  Business_Share_NW   = make_pct_labels(bus_share_nw),
                  Business_50pct_Plus = make_pct_labels(bus_half_plus)) %>%
        as.data.frame())

# ##################################################################### #
# SECTION 3: The transfer window
# ##################################################################### #

# ---- 3a: share of wealth held by 70+ [APPENDIX #1] ------------------ #
# Log retains all three upper tiers; chart plots $30M+ vs. Next 9%
older_share <- df %>%
  filter(tier %in% upper_tiers) %>%
  group_by(year, tier) %>%
  summarise(n_unw        = n_distinct(hh_id[older]),
            wealth_share = agg_ratio(networth * older, networth, wgt),
            hh_share     = wtd_share(older, wgt),
            older_wealth = sum(wgt * networth * older),
            .groups = "drop") %>%
  suppress_thin(c("wealth_share", "hh_share", "older_wealth"), "3 older share")

print(paste0("Share of each tier's wealth held by households ", older_age, "+ (comparison years):"))
print(older_share %>%
        filter(year %in% c(compare_years, prior_year, data_year)) %>%
        arrange(desc(tier), year) %>%
        mutate(wealth_share = make_pct_labels(wealth_share),
               hh_share     = make_pct_labels(hh_share),
               older_wealth = dollar_short(older_wealth)) %>%
        as.data.frame())

line_with_end_labels(
  older_share %>%
    filter(tier %in% compare_tiers) %>%
    mutate(tier = as.character(tier)),
  "wealth_share", "tier", make_pct_labels, tier_colors[compare_tiers],
  paste0("Wealth at the Top Is Getting Older\n",
         "Share Held by Households ", older_age, "+"),
  paste0("Share of Tier's Wealth Held by ", older_age, "+"),
  "03_older_share_by_tier.jpeg",
  note = paste0("Note: ", baseline_year, " $30M+ omitted due to small sample size (n < ", min_cell_n, ")."))

# ---- 3b: $30M+ asset mix by age [APPENDIX #2] ----------------------- #
mix_by_age <- asset_mix(df_year %>%
                          filter(over_30m) %>%
                          mutate(age_group = factor(ifelse(older,
                                                           paste0(older_age, "+"),
                                                           paste0("Under ", older_age)),
                                                    levels = c(paste0("Under ", older_age),
                                                               paste0(older_age, "+")))),
                        age_group)

print("Respondents behind the $30M+ asset mix by age:")
print(mix_by_age %>% distinct(age_group, n_unw) %>% as.data.frame())

text_labels <- mix_by_age %>%
  group_by(age_group) %>%
  arrange(desc(component)) %>%
  mutate(pos     = cumsum(share) - share / 2,
         txt_col = ifelse(as.character(component) %in% mix_light_fills,
                          wealth_dark, "white")) %>%
  ungroup() %>%
  filter(share >= 0.05)

plot <- ggplot(mix_by_age, aes(x = age_group, y = share, fill = component)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(data = text_labels,
            aes(x = age_group, y = pos, label = make_pct_labels(share)),
            col = text_labels$txt_col, size = label_size_small) +
  scale_fill_manual(values = mix_colors, breaks = mix_levels) +
  scale_y_continuous(label = percent_format(accuracy = 1)) +
  wealth_theme +
  theme(legend.title = element_blank(),
        legend.position = "right",
        legend.text = element_text(size = 7)) +
  ggtitle(paste0("Older $30M+ Owners Haven't De-Risked\n",
                 "Share of Total Assets by Age, ", data_year)) +
  labs(x = NULL, y = "Share of Total Assets")

save_chart(plot, paste0(out_path, "/03_30m_asset_mix_by_age.jpeg"), src = source_string)

# ##################################################################### #
# SECTION 4: Embedded gains and the step-up
# ##################################################################### #

retirement_share <- df_year %>%
  group_by(tier) %>%
  summarise(n_unw = n_distinct(hh_id),
            share = agg_ratio(retqliq, networth, wgt),
            .groups = "drop")

if(has_vars(kg_vars)){
  
  # ---- 4a: unrealized gains by tier [MAIN #3] ----------------------- #
  gains_tier <- df_year %>%
    group_by(tier) %>%
    summarise(n_unw = n_distinct(hh_id),
              `Private business`  = agg_ratio(kgbus,   networth, wgt),
              `Primary residence` = agg_ratio(kghouse, networth, wgt),
              `Other real estate` = agg_ratio(kgore,   networth, wgt),
              `Stocks & funds`    = agg_ratio(kgstmf,  networth, wgt),
              total               = agg_ratio(kgtotal, networth, wgt),
              .groups = "drop")
  
  total_labels <- gains_tier %>%
    left_join(retirement_share %>% select(tier, ret_share = share), by = "tier")
  
  print("Unrealized gains vs. retirement accounts as a share of net worth, by tier:")
  print(total_labels %>%
          arrange(desc(tier)) %>%
          transmute(Tier = as.character(tier),
                    n_unw,
                    Private_Business    = make_pct_labels(`Private business`),
                    Stocks_Funds        = make_pct_labels(`Stocks & funds`),
                    Other_RE            = make_pct_labels(`Other real estate`),
                    Primary_Residence   = make_pct_labels(`Primary residence`),
                    Total_Gains         = make_pct_labels(total),
                    Retirement_Accounts = make_pct_labels(ret_share)) %>%
          as.data.frame())
  
  gain_levels <- c("Private business", "Stocks & funds", "Other real estate",
                   "Primary residence")
  
  gains_long <- gains_tier %>%
    select(-total, -n_unw) %>%
    pivot_longer(-tier, names_to = "source", values_to = "share") %>%
    mutate(source = factor(source, levels = rev(gain_levels)))
  
  plot <- ggplot(gains_long, aes(x = tier, y = share, fill = source)) +
    geom_bar(stat = "identity", width = 0.7) +
    geom_text(data = total_labels,
              aes(x = tier, y = total, label = make_pct_labels(total)),
              inherit.aes = FALSE, vjust = -0.5,
              col = wealth_dark, size = label_size) +
    scale_fill_manual(values = setNames(c(wealth_dark, wealth_mid,
                                          wealth_aqua, wealth_aqua_pale),
                                        gain_levels),
                      breaks = gain_levels) +
    scale_y_continuous(label = percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.10))) +
    wealth_theme +
    theme(legend.title = element_blank(),
          legend.position = "bottom") +
    ggtitle(paste0("How Much Is Untaxed Gains?\n",
                   "Unrealized Gains / Net Worth, ", data_year)) +
    labs(x = NULL, y = "Share of Net Worth")
  
  save_chart(plot, paste0(out_path, "/04_unrealized_gains_by_tier.jpeg"), src = source_string)
  
  # ---- 4b: $30M+ vs. Next 9% gains by age [APPENDIX #3] ------------- #
  gains_age <- df_year %>%
    filter(tier %in% compare_tiers) %>%
    mutate(age_group = factor(ifelse(older,
                                     paste0(older_age, "+"),
                                     paste0("Under ", older_age)),
                              levels = c(paste0("Under ", older_age),
                                         paste0(older_age, "+")))) %>%
    group_by(tier, age_group) %>%
    summarise(n_unw       = n_distinct(hh_id),
              gains_share = agg_ratio(kgtotal, networth, wgt),
              gains_total = sum(wgt * kgtotal),
              .groups = "drop") %>%
    suppress_thin(c("gains_share", "gains_total"), "4b gains by age")
  
  print("$30M+ vs. Next 9%: unrealized gains by age of head:")
  print(gains_age %>%
          arrange(desc(tier), age_group) %>%
          mutate(gains_share = make_pct_labels(gains_share),
                 gains_total = dollar_short(gains_total)) %>%
          as.data.frame())
  
  plot <- ggplot(gains_age, aes(x = age_group, y = gains_share, fill = tier)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8),
             width = 0.75) +
    geom_text(aes(label = make_pct_labels(gains_share)),
              position = position_dodge(width = 0.8), vjust = -0.5,
              col = wealth_dark, size = label_size_small) +
    scale_fill_manual(values = setNames(c(wealth_aqua, wealth_dark), compare_tiers)) +
    scale_y_continuous(label = percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.10))) +
    wealth_theme +
    theme(legend.title = element_blank(),
          legend.position = "bottom") +
    ggtitle(paste0("Embedded Gains Stay High Into Retirement\n",
                   "Unrealized Gains / Net Worth by Age, ", data_year)) +
    labs(x = "Age of Head of Household", y = "Share of Net Worth")
  
  save_chart(plot, paste0(out_path, "/04_top_tier_gains_by_age.jpeg"), src = source_string)
  
} else {
  message("SECTION 4: kg variables not in stack - skipping unrealized gains.")
}

# ##################################################################### #
# SECTION 5: Transfer intent, giving, trusts & advisors
# ##################################################################### #

tier_plus_30m <- function(d){
  d %>% mutate(group = tier)
}

# ---- 5a: inheritance stats (log only) ------------------------------- #
if(has_vars("inh_expect")){
  inh_expect_tier <- tier_plus_30m(df_year) %>%
    group_by(group) %>%
    summarise(n_unw = n_distinct(hh_id),
              share = wtd_share(inh_expect == 1, wgt),
              .groups = "drop") %>%
    suppress_thin("share", "5a expects inheritance")
  
  print("Share expecting to receive an inheritance:")
  print(inh_expect_tier %>% mutate(share = make_pct_labels(share)) %>%
          as.data.frame())
}

if(has_vars("inh_amt")){
  inh_amt_tier <- tier_plus_30m(df_year %>% filter(inherited, inh_amt > 0)) %>%
    group_by(group) %>%
    summarise(n_unw        = n_distinct(hh_id),
              median_amt   = wtd_median(inh_amt, wgt),
              inh_share_nw = agg_ratio(inh_amt, networth, wgt),
              .groups = "drop") %>%
    suppress_thin(c("median_amt", "inh_share_nw"), "5a inheritance amounts")
  
  print("Among those who inherited:")
  print(inh_amt_tier %>%
          mutate(median_amt   = dollar_short(median_amt),
                 inh_share_nw = make_pct_labels(inh_share_nw)) %>%
          as.data.frame())
}

# ---- 5b: bequest intent [APPENDIX #4] ------------------------------- #
if(has_vars("bequest_expect")){
  
  bequest_levels <- c("Yes", "Possibly", "No")
  
  bequest_tier <- tier_plus_30m(df_year) %>%
    filter(!is.na(bequest_expect)) %>%
    group_by(group) %>%
    summarise(n_unw    = n_distinct(hh_id),
              Yes      = wtd_share(bequest_expect == "Yes", wgt),
              Possibly = wtd_share(bequest_expect == "Possibly", wgt),
              No       = wtd_share(bequest_expect == "No", wgt),
              .groups = "drop") %>%
    suppress_thin(bequest_levels, "5b bequest intent")
  
  print("Expect to leave a sizable estate, by group:")
  print(bequest_tier %>% mutate(across(all_of(bequest_levels), make_pct_labels)) %>%
          as.data.frame())
  
  bequest_long <- bequest_tier %>%
    select(group, all_of(bequest_levels)) %>%
    pivot_longer(-group, names_to = "answer", values_to = "share") %>%
    mutate(answer = factor(answer, levels = rev(bequest_levels)))
  
  text_labels <- bequest_long %>%
    group_by(group) %>%
    arrange(desc(answer)) %>%
    mutate(pos     = cumsum(share) - share / 2,
           txt_col = ifelse(answer == "Yes", "white", wealth_dark)) %>%
    ungroup() %>%
    filter(share >= 0.05)
  
  plot <- ggplot(bequest_long, aes(x = group, y = share, fill = answer)) +
    geom_bar(stat = "identity", width = 0.7) +
    geom_text(data = text_labels,
              aes(x = group, y = pos, label = make_pct_labels(share)),
              col = text_labels$txt_col, size = label_size_small) +
    scale_fill_manual(values = c(Yes      = wealth_dark,
                                 Possibly = wealth_aqua,
                                 No       = wealth_gray),
                      breaks = bequest_levels) +
    scale_y_continuous(label = percent_format(accuracy = 1)) +
    wealth_theme +
    theme(legend.title = element_blank(),
          legend.position = "bottom") +
    ggtitle(paste0("Who Expects to Leave an Estate?\n",
                   "Share by Wealth Tier, ", data_year)) +
    labs(x = NULL, y = "Share of Households")
  
  save_chart(plot, paste0(out_path, "/05_bequest_expect_by_tier.jpeg"), src = source_string)
  
} else {
  message("SECTION 5b: bequest_expect not in stack - skipping.")
}

# ---- 5c: giving while living [MAIN #4] ------------------------------ #
if(has_vars(c("charity_500", "charity_amt"))){
  
  giving_tier <- tier_plus_30m(df %>% filter(year %in% c(prior_year, data_year))) %>%
    group_by(year, group) %>%
    summarise(n_unw           = n_distinct(hh_id),
              gave            = wtd_share(charity_500 == 1, wgt),
              median_gift     = ifelse(any(charity_amt > 0),
                                       wtd_median(charity_amt[charity_amt > 0],
                                                  wgt[charity_amt > 0]),
                                       NA_real_),
              gifts_share_inc = agg_ratio(charity_amt, income, wgt),
              gifts_share_nw  = agg_ratio(charity_amt, networth, wgt),
              .groups = "drop") %>%
    suppress_thin(c("gave", "median_gift", "gifts_share_inc", "gifts_share_nw"),
                  "5c giving") %>%
    mutate(period = period_factor(year))
  
  print("Charitable giving by group:")
  print(giving_tier %>%
          mutate(gave            = make_pct_labels(gave),
                 median_gift     = dollar_short(median_gift),
                 gifts_share_inc = make_pct_labels(gifts_share_inc, 1),
                 gifts_share_nw  = make_pct_labels(gifts_share_nw, 2)) %>%
          select(-period) %>%
          as.data.frame())
  
  plot <- ggplot(giving_tier, aes(x = group, y = gifts_share_nw, fill = period)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8),
             width = 0.75) +
    geom_text(aes(label = make_pct_labels(gifts_share_nw, 2)),
              position = position_dodge(width = 0.8), vjust = -0.5,
              col = wealth_dark, size = label_size_small) +
    period_fill_scale() +
    scale_y_continuous(label = percent_format(accuracy = 0.1),
                       expand = expansion(mult = c(0, 0.12))) +
    wealth_theme +
    theme(legend.title = element_blank(),
          legend.position = "bottom") +
    ggtitle(paste0("Giving While Living Remains Modest\n",
                   "Annual Charitable Gifts / Net Worth")) +
    labs(x = NULL, y = "Charitable Gifts / Net Worth")
  
  save_chart(plot, paste0(out_path, "/05_giving_share_of_nw.jpeg"), src = source_string_2yr)
  
} else {
  message("SECTION 5c: charity variables not in stack - skipping.")
}

# ---- 5d: trust ownership [MAIN #5] ---------------------------------- #
if(has_vars(c("trusts", "has_trust"))){
  
  trust_tier <- tier_plus_30m(df %>% filter(year %in% c(prior_year, data_year))) %>%
    group_by(year, group) %>%
    summarise(n_unw       = n_distinct(hh_id),
              has_trust   = wtd_share(has_trust == 1, wgt),
              trust_share = agg_ratio(trusts, networth, wgt),
              .groups = "drop") %>%
    suppress_thin(c("has_trust", "trust_share"), "5d trusts") %>%
    mutate(period = period_factor(year))
  
  print("Trust ownership and share of net worth, by tier:")
  print(trust_tier %>%
          arrange(desc(year), group) %>%
          transmute(Year = as.character(year),
                    Group = as.character(group),
                    n_unw,
                    Has_Trust       = make_pct_labels(has_trust),
                    Trusts_Share_NW = make_pct_labels(trust_share, 1)) %>%
          as.data.frame())
  
  note_trusts <- str_wrap(
    "Note: The SCF tracks trusts with an equity interest and likely undercounts revocable living trusts.",
    width = caption_wrap)
  
  plot <- ggplot(trust_tier, aes(x = group, y = has_trust, fill = period)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8),
             width = 0.75) +
    geom_text(aes(label = make_pct_labels(has_trust)),
              position = position_dodge(width = 0.8), vjust = -0.5,
              col = wealth_dark, size = label_size_small) +
    period_fill_scale() +
    scale_y_continuous(label = percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.12))) +
    wealth_theme +
    theme(legend.title = element_blank(),
          legend.position = "bottom") +
    ggtitle(paste0("Trust Adoption Is Rising at the Top\n",
                   "Share of Households with a Trust")) +
    labs(x = NULL, y = "Share of Households", caption = note_trusts)
  
  save_chart(plot, paste0(out_path, "/05_trusts_by_tier.jpeg"), src = source_string_2yr)
  
} else {
  message("SECTION 5d: trust variables not in stack - skipping.")
}

# ---- 5e: who uses professionals [APPENDIX #5] ----------------------- #
# Chart plots Bottom 90%, Next 9%, and $30M+; log prints all four tiers
if(has_vars(c("ifinpro", "ifinplan"))){
  
  pro_time <- df %>%
    filter(!is.na(ifinpro), tier %in% pro_tiers_plot) %>%
    mutate(uses_pro = (ifinpro == 1 | ifinplan == 1)) %>%
    group_by(year, tier) %>%
    summarise(share = wtd_share(uses_pro, wgt), .groups = "drop") %>%
    mutate(tier = as.character(tier))
  
  line_with_end_labels(
    pro_time, "share", "tier", make_pct_labels, tier_colors[pro_tiers_plot],
    paste0("Who Relies on Professionals\n",
           "For Saving/Investing Decisions?"),
    "Share of Households",
    "05_uses_professionals_over_time.jpeg")
  
  pro_tier <- tier_plus_30m(df_year) %>%
    group_by(group) %>%
    summarise(n_unw   = n_distinct(hh_id),
              planner = wtd_share(ifinplan == 1, wgt),
              pro     = wtd_share(ifinpro == 1, wgt),
              either  = wtd_share(ifinplan == 1 | ifinpro == 1, wgt),
              .groups = "drop") %>%
    suppress_thin(c("planner", "pro", "either"), "5e professionals")
  
  print(paste0("Use of financial professionals by tier, ", data_year, ":"))
  print(pro_tier %>%
          transmute(Group = as.character(group),
                    n_unw,
                    Financial_Planner        = make_pct_labels(planner),
                    Lawyer_CPA_Banker_Broker = make_pct_labels(pro),
                    Either                   = make_pct_labels(either)) %>%
          as.data.frame())
  
} else {
  message("SECTION 5e: ifinpro/ifinplan not in stack - skipping.")
}

# ##################################################################### #
# SECTION 6: Who the new exemption reaches
# ##################################################################### #

# ---- 6a: above or near own exemption line [APPENDIX #6] ------------- #
exempt_status <- df %>%
  group_by(year) %>%
  summarise(`Above their exemption` = sum(wgt[above_line]),
            `Within 50% below it`   = sum(wgt[near_line]),
            n_above = n_distinct(hh_id[above_line]),
            n_near  = n_distinct(hh_id[near_line]),
            .groups = "drop")

print("Households above / near their own exemption line:")
print(exempt_status %>%
        mutate(across(c(`Above their exemption`, `Within 50% below it`),
                      make_round_count)) %>%
        as.data.frame())

note_near_line <- str_wrap(paste0(
  "Note: 'Near' = within 50% below exemption ($15M-$30M married, $7.5M-$15M single), in ",
  dollar_year, " dollars."),
  width = caption_wrap)

line_with_end_labels(
  exempt_status %>%
    select(year, `Above their exemption`, `Within 50% below it`) %>%
    pivot_longer(-year, names_to = "status", values_to = "households") %>%
    mutate(status = ifelse(status == "Above their exemption", "Above", "Near")),
  "households", "status", make_round_count,
  c(Above = wealth_dark, Near = wealth_aqua_line),
  paste0("Above or Near the Exemption\n",
         "Married $30M & Single $15M"),
  "Total U.S. Households",
  "06_households_above_near_exemption.jpeg",
  y_scale = comma,
  note = note_near_line)

# Married vs. single, data year (log only)
exempt_marital <- df_year %>%
  mutate(status = ifelse(married_flag, "Married ($30M line)", "Single ($15M line)")) %>%
  group_by(status) %>%
  summarise(n_unw  = n_distinct(hh_id[above_line | near_line]),
            above  = sum(wgt[above_line]),
            near   = sum(wgt[near_line]),
            excess = sum(wgt * pmax(networth - exempt_line, 0)),
            .groups = "drop") %>%
  suppress_thin(c("above", "near", "excess"), "6 exemption by marital status")

print(paste0("Exemption exposure by marital status, ", data_year, ":"))
print(exempt_marital %>%
        transmute(Household     = status,
                  n_unw,
                  Above_Line    = make_round_count(above),
                  Within_50pct  = make_round_count(near),
                  NW_Above_Line = dollar_short(excess)) %>%
        as.data.frame())

# ---- 6b: 10-year real growth projection [MAIN #6] ------------------- #
projection <- map_dfr(growth_rates, function(g){
  df_year %>%
    summarise(households = sum(wgt[networth * (1 + g)^projection_years >= exempt_line])) %>%
    mutate(scenario = paste0(g * 100, "% real growth"))
}) %>%
  bind_rows(tibble(households = sum(df_year$wgt[df_year$above_line]),
                   scenario = paste0("Today (", data_year, ")")), .) %>%
  mutate(scenario = factor(scenario, levels = scenario))

print(paste0("Illustrative: households above their line after ",
             projection_years, " years:"))
print(projection %>% mutate(households = make_round_count(households)) %>%
        as.data.frame())

note_projection <- str_wrap(paste0(
  "Note: Illustrative; constant real growth from ", data_year,
  " net worth with no spending, gifts, or deaths. Inflation-indexed line."),
  width = caption_wrap)

plot <- ggplot(projection, aes(x = scenario, y = households)) +
  geom_bar(stat = "identity",
           fill = c(prior_year_color, rep(wealth_dark, length(growth_rates))),
           width = 0.6) +
  geom_text(aes(label = make_round_count(households)), vjust = -0.5,
            col = wealth_dark, size = label_size) +
  scale_y_continuous(label = comma, expand = expansion(mult = c(0, 0.10))) +
  wealth_theme +
  ggtitle(paste0("How Many Could Cross the Line in ", projection_years, " Years?\n",
                 "Married ($30M+) & Single ($15M+) Households")) +
  labs(x = NULL, y = "Households Above Their Exemption",
       caption = note_projection)

save_chart(plot, paste0(out_path, "/06_exemption_projection.jpeg"), src = source_string)

# ##################################################################### #
# SECTION 7: Sanity checks
# ##################################################################### #

print("Households represented by year (should match Fed totals):")
print(df %>% group_by(year) %>%
        summarise(households = make_round_count(sum(wgt)), .groups = "drop") %>%
        as.data.frame())

print("Unweighted respondents per tier, by year:")
print(df %>% group_by(year, tier) %>%
        summarise(n = n_distinct(hh_id), .groups = "drop") %>%
        pivot_wider(names_from = tier, values_from = n) %>%
        as.data.frame())

print("Weighted share in top 1% (should be ~1.0%):")
print(df %>% group_by(year) %>%
        summarise(share = make_pct_labels(wtd_share(top1, wgt), 2),
                  .groups = "drop") %>%
        as.data.frame())

p99_over_30m <- thresholds %>% filter(nw_p99 > exemption_married)
if(nrow(p99_over_30m) > 0){
  warning("Top 1% threshold is above $30M in: ",
          paste(p99_over_30m$year, collapse = ", "),
          " - $30M+ is no longer a subset of the top 1%.")
}

neg_other <- df %>% group_by(year) %>%
  summarise(other = sum(wgt * mix_other), .groups = "drop") %>%
  filter(other < 0)
if(nrow(neg_other) > 0){
  warning("'Other' asset bucket is negative in aggregate for: ",
          paste(neg_other$year, collapse = ", "),
          " - a component is double counted.")
}

if(nrow(thin_log) > 0){
  print("Suppressed cells (fewer than min_cell_n respondents):")
  print(thin_log %>% select(table, everything()) %>% as.data.frame())
} else {
  print("No cells suppressed.")
}

########################## Close the log ############################## #

cat("\nRun finished: ", format(Sys.time()), "\n", sep = "")

globalCallingHandlers(NULL)
sink()
close(log_con)

print(paste0("Log saved to: ", log_file))

# ############################  End  ################################## #