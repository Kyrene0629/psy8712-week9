# Script Settings and Resources
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(tidyverse)
library(rvest)


# Data Import and Cleaning
# get the required urls from the cnbs section page
cnbc_urls <- c(
  "https://www.cnbc.com/business/",
  "https://www.cnbc.com/investing/",
  "https://www.cnbc.com/technology/",
  "https://www.cnbc.com/politics/"
)

# use labels to identify which section that each headline comes from
cnbc_sources <- c(
  "Business",
  "Investing",
  "Tech",
  "Politics"
)

# use the empty list to store one tibble per section so later i can use it for the loop, in the loop, it visits each page, scraps headlines, calculate the headline lengths, and add the corrct soruce label
cnbc_list <- list()
for (i in 1:length(cnbc_urls)) {
  cnbc_page <- read_html(cnbc_urls[i]) # read html for each section page at a time
  section_headlines <- cnbc_page |> # pull the headline text from the page
    html_elements(".Card-title") |>
    html_text2()
  section_tbl <- tibble( # turns the scrapped headlines into a tibble, no extra space, counts how many words in each headline, add the section name, remobe headlines that are blank and duplicated
    headline = section_headlines
  ) |>
    mutate(
      headline = str_squish(headline),
      length = str_count(headline, "\\S+"),
      source = cnbc_sources[i]
    ) |>
    filter(headline != "") |>
    distinct()
  cnbc_list[[i]] <- section_tbl # assign the cleaned tibble into the list
}

# combines the tibbles into a dataset and make source a factor and make the sections in order following the instruction
cnbc_tbl <- bind_rows(cnbc_list) |>
  mutate(
    source = factor(
      source,
      levels = c("Business", "Investing", "Tech", "Politics")
    )
  )


# Visualization
# use boxplot to compare headline length by four CNBC source, source is categorical variable and length is continuous variable
cnbc_plot <- ggplot(cnbc_tbl,aes(x = source, y = length)) +
  geom_boxplot() +
  labs(
    x = "Source",
    y = "Headline Length",
    title = "Headline Length by CNBC Source"
  )
# show the boxplot
cnbc_plot


# Analysis
# use ANOVA to test whether the mean leadline length differ across the four cnbc sourcs
cnbc_aov <- aov(
  formula = length ~ source,
  data = cnbc_tbl
)

# show the ANOVA result in the console
anova(cnbc_aov)
# save the summary table into anova_tbl to set up for building the publication sentence
anova_tbl <- summary(cnbc_aov)[[1]]


# Publication
# The results of an ANOVA comparing lengths across sources was F(3, 130) = 2.12, p = .10. This test was not statistically significant. 
# select df, residual df, F statisics, ad p value
dfn_value <- anova_tbl[1, "Df"]
dfd_value <- anova_tbl[2, "Df"]
f_value <- anova_tbl[1, "F value"]
p_value <- anova_tbl[1, "Pr(>F)"]

# F round to two decimals and have leaidng zero
# p round to two decimals and no leaidng zero
f_text <- sprintf("%.2f", f_value)
p_text <- sprintf("%.2f", p_value)
p_text <- sub("^0", "", p_text)

# depend on whether p value is below 0.05 or not, the publication sentence will show "was" or "was not"
sig_text <- ifelse(
  test = p_value < .05,
  yes = "was",
  no = "was not"
)

# # below is to output a line of text in the console using this template following the assignment instruction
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

# print the publicaion sentence in the console
cat(publication_text, "\n")

