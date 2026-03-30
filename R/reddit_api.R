# Script Settings and Resources
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(tidyverse)
library(RedditExtractoR)

# Data Import and Cleaning
# find the post title text of at least a month's worth of posts on https://www.reddit.com/r/rstats/Links to an external site.
rstats_urls <- find_thread_urls(
  subreddit = "rstats",
  sort_by = "new",
  period = "month"
)

# get the post content and take the metadata needed for the tbl later
rstats_content <- get_thread_content(
  urls = rstats_urls$url
)

# post, scores, and comments are attributes, then i select the variables of interest based on the assignment instruction, then i rename them to match post, upvotes, and comments
rstats_tbl <- as_tibble(rstats_content$threads) |>
  select(
    title,
    score,
    comments
  ) |>
  rename(
    post = title,
    upvotes = score
  )


# Visualization
# show tidyverse visualization of the relationship between upvotes and comments
# i create a scatterplot with a linear model to show the strength of the relationship
rstats_plot <- ggplot(rstats_tbl, aes(x = upvotes, y = comments)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Upvotes",
    y = "Comments",
    title = "Relationship Between Upvotes and Comments on rstats Posts"
  )
rstats_plot


# Analysis
rstats_cor <- cor.test(
  x = rstats_tbl$upvotes,
  y = rstats_tbl$comments
)
rstats_cor

# Publication
cor_value <- unname(rstats_cor$estimate)
df_value <- unname(rstats_cor$parameter)
p_value <- rstats_cor$p.value

cor_text <- sprintf("%.2f", cor_value)
cor_text <- sub("^0", "", cor_text)
cor_text <- sub("^-0", "-.", cor_text)

p_text <- sprintf("%.2f", p_value)
p_text <- sub("^0", "", p_text)

sig_text <- ifelse(
  test = p_value < .05,
  yes = "was",
  no = "was not"
)

publication_text <- paste0(
  "The correlation between upvotes and comments was r(",
  sprintf("%.0f", df_value),
  ") = ",
  cor_text,
  ", p = ",
  p_text,
  ". This test ",
  sig_text,
  " statistically significant."
)

cat(publication_text, "\n")


