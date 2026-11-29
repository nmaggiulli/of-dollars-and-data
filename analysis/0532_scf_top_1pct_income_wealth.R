cat("\014") # Clear your console
rm(list = ls()) #clear your environment

########################## Load in header file ######################## #
setwd("~/git/of_dollars_and_data")
source(file.path(paste0(getwd(),"/header.R")))

########################## Load in Libraries ########################## #

library(scales)
library(Hmisc)
library(tidyverse)

options(width = 200)

########################## Parameters ################################# #

data_year   <- 2025
# The SCF asks about income for the PRIOR calendar year (2025 survey = 2024 income)
income_year <- data_year - 1

top_prob <- 0.99   # "Top 1%"

agecl_order <- c("<35", "35-44", "45-54", "55-64", "65-74", "75+")

# Age groups summed for the "55 or older" line in the text
older_groups <- c("55-64", "65-74", "75+")

income_color <- chart_standard_color
wealth_color <- "#E69F00"

########################## Output paths ############################### #

folder_name <- "0532_scf_top1_income_vs_wealth"
base_path   <- paste0(exportdir, folder_name)
out_path    <- paste0(base_path, "/", data_year)

dir.create(file.path(paste0(base_path)), showWarnings = FALSE)
dir.create(file.path(paste0(out_path)), showWarnings = FALSE)

log_path <- paste0(out_path, "/post_numbers_", data_year, ".txt")
if(file.exists(log_path)){ file.remove(log_path) }

# Print to the console and append to the log file
log_line <- function(...){
  txt <- paste0(...)
  cat(txt, "\n", sep = "")
  cat(txt, "\n", sep = "", file = log_path, append = TRUE)
}

########################## Load data ################################## #

scf_stack_all <- readRDS(paste0(localdir, "0003_scf_stack.Rds"))

stopifnot(data_year %in% scf_stack_all$year)

df <- scf_stack_all %>%
  filter(year == data_year) %>%
  select(hh_id, imp_id, income, networth, wgt, agecl) %>%
  mutate(agecl = factor(as.character(agecl), levels = agecl_order))

stopifnot(!any(is.na(df$agecl)))

n_hh  <- n_distinct(df$hh_id)
# imp_id is a unique row ID in the stack, so count implicates as rows per household
n_imp <- nrow(df) / n_hh
stopifnot(n_imp == round(n_imp))

source_string <- paste0("Source:  Survey of Consumer Finances, ", data_year,
                        " (OfDollarsAndData.com)")

note_string <- str_wrap(paste0("Note:  Calculations based on weighted data from ",
                               formatC(n_hh, digits = 0, format = "f",
                                       big.mark = ","),
                               " U.S. households. Income is for ", income_year, "."),
                        width = 85)

########################## Helpers #################################### #

wtd_q <- function(x, w, p){ as.numeric(wtd.quantile(x, weights = w, probs = p)) }

fmt_pct <- function(x, digits = 0){
  paste0(formatC(100 * x, format = "f", digits = digits), "%")
}

# Chart label: show "<1%" for small nonzero shares instead of "0%"
pct_label <- function(x){
  ifelse(x > 0 & x < 0.005, "<1%", fmt_pct(x, 0))
}

########################## Top 1% flags ############################### #
# Weights are applied across all implicates at once (same as the other
# SCF scripts).

inc_top <- wtd_q(df$income,   df$wgt, top_prob)
nw_top  <- wtd_q(df$networth, df$wgt, top_prob)

age_dist <- bind_rows(
  df %>% filter(income   >= inc_top) %>% mutate(set = "Top 1% by Income"),
  df %>% filter(networth >= nw_top)  %>% mutate(set = "Top 1% by Wealth")
) %>%
  group_by(set, agecl) %>%
  summarise(w      = sum(wgt),
            n_rows = n(),
            .groups = "drop") %>%
  complete(set, agecl, fill = list(w = 0, n_rows = 0)) %>%
  group_by(set) %>%
  mutate(share     = w / sum(w),
         sample_hh = n_rows / n_imp) %>%
  ungroup()

########################## Console check ############################## #
# Unrounded shares and sample support behind each bar. Check the small
# cells (e.g., wealth <35) before quoting them.

inc_top_by_imp <- df %>%
  group_by(hh_id) %>%
  mutate(imp_num = row_number()) %>%
  group_by(imp_num) %>%
  summarise(v = wtd_q(income, wgt, top_prob), .groups = "drop") %>%
  pull(v)

share_both <- sum(df$wgt[df$income >= inc_top & df$networth >= nw_top]) /
  sum(df$wgt[df$networth >= nw_top])

log_line("TOP 1% THRESHOLDS (", data_year, " SCF, income for ", income_year, ")")
log_line("  Top 1% household income line:          ", format_as_dollar(inc_top))
log_line("  Income line range across implicates:   ",
         format_as_dollar(min(inc_top_by_imp)), " - ", format_as_dollar(max(inc_top_by_imp)))
log_line("  Top 1% net worth line:                 ", format_as_dollar(nw_top))
log_line("  Of top 1% by wealth, share also top 1% by income: ", fmt_pct(share_both, 1))
log_line("")

print(age_dist %>%
        transmute(Group = set,
                  Age   = agecl,
                  Share = fmt_pct(share, 2),
                  `Sample HH` = formatC(sample_hh, format = "f", digits = 1)) %>%
        as.data.frame(), row.names = FALSE)

cat("\nShare 55 or older:\n")
print(age_dist %>%
        filter(agecl %in% older_groups) %>%
        group_by(Group = set) %>%
        summarise(`55+` = fmt_pct(sum(share), 1), .groups = "drop") %>%
        as.data.frame(), row.names = FALSE)

########################## Chart ###################################### #

to_plot <- age_dist %>%
  mutate(label = pct_label(share))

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

ggsave(file_path, plot, width = 15, height = 12, units = "cm")

# ############################  End  ################################## #