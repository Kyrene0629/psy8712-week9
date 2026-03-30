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
ggplot(rstats_tbl, aes(x = upvotes, y = comments)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Upvotes",
    y = "Comments",
    title = "Relationship Between Upvotes and Comments on rstats Posts"
  )


