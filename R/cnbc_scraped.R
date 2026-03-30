# Script Settings and Resources
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(tidyverse)
library(rvest)


# Data Import and Cleaning
cnbc_urls <- c(
  "https://www.cnbc.com/business/",
  "https://www.cnbc.com/investing/",
  "https://www.cnbc.com/technology/",
  "https://www.cnbc.com/politics/"
)

cnbc_sources <- c(
  "Business",
  "Investing",
  "Tech",
  "Politics"
)

cnbc_list <- list()
for (i in 1:length(cnbc_urls)) {
  cnbc_page <- read_html(cnbc_urls[i])
  section_headlines <- cnbc_page |>
    html_elements(".Card-title") |>
    html_text2()
  section_tbl <- tibble(
    headline = section_headlines
  ) |>
    mutate(
      headline = str_squish(headline),
      length = str_count(headline, "\\S+"),
      source = cnbc_sources[i]
    ) |>
    filter(headline != "") |>
    distinct()
  cnbc_list[[i]] <- section_tbl
}

cnbc_tbl <- bind_rows(cnbc_list) |>
  mutate(
    source = factor(
      source,
      levels = c("Business", "Investing", "Tech", "Politics")
    )
  )


# Visualization
cnbc_plot <- ggplot(cnbc_tbl,aes(x = source, y = length)) +
  geom_boxplot() +
  labs(
    x = "Source",
    y = "Headline Length",
    title = "Headline Length by CNBC Source"
  )
cnbc_plot


# Analysis
cnbc_aov <- aov(
  formula = length ~ source,
  data = cnbc_tbl
)

anova(cnbc_aov)
anova_tbl <- summary(cnbc_aov)[[1]]


# Publication
dfn_value <- anova_tbl[1, "Df"]
dfd_value <- anova_tbl[2, "Df"]
f_value <- anova_tbl[1, "F value"]
p_value <- anova_tbl[1, "Pr(>F)"]

f_text <- sprintf("%.2f", f_value)
p_text <- sprintf("%.2f", p_value)
p_text <- sub("^0", "", p_text)

sig_text <- ifelse(
  test = p_value < .05,
  yes = "was",
  no = "was not"
)

publication_text <- paste0(
  "The results of an ANOVA comparing lengths across sources was F(",
  sprintf("%.0f", dfn_value),
  ", ",
  sprintf("%.0f", dfd_value),
  ") = ",
  f_text,
  ", p = ",
  p_text,
  ". This test ",
  sig_text,
  " statistically significant."
)

cat(publication_text, "\n")

