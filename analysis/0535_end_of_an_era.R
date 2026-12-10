cat("\014") # Clear your console
rm(list = ls()) #clear your environment

########################## Load in header file ######################## #
setwd("~/git/of_dollars_and_data")
source(file.path(paste0(getwd(),"/header.R")))

########################## Load in Libraries ########################## #

library(scales)
library(readxl)
library(lubridate)
library(stringr)
library(ggrepel)
library(survey)
library(lemon)
library(mitools)
library(Hmisc)
library(xtable)
library(gt)
library(tidyverse)

folder_name <- "0535_end_of_an_era"
out_path <- paste0(exportdir, folder_name)
dir.create(file.path(paste0(out_path)), showWarnings = FALSE)

########################## Start Program Here ######################### #

blog_data <- read_excel(paste0(importdir, "/0535_end_of_an_era/blog_data.xlsx"))

to_plot <- blog_data

file_path <- paste0(out_path, "/odad_pageviews_2017_2026.jpeg")
source_string <- paste0("Source: Google Analytics (OfDollarsAndData.com)")

min_year <- min(blog_data$year)
max_year <- max(blog_data$year)

plot <- ggplot(to_plot, aes(x = year, y = pageviews)) +
  geom_bar(stat = "identity", fill = chart_standard_color) +
  geom_text(aes(label = paste0(round(pageviews / 1e6, 1), "M")),
            vjust = -0.5, size = 3) +
  scale_y_continuous(label = comma) +
  scale_x_continuous(breaks = seq(min_year, max_year, 1)) +
  of_dollars_and_data_theme +
  ggtitle(paste0("Of Dollars And Data Pageviews by Year")) +
  labs(x = "Year", y = "Total Pageviews",
       caption = paste0(source_string))

# Save the plot
ggsave(file_path, plot, width = 15, height = 12, units = "cm")

# ############################  End  ################################## #