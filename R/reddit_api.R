# Script Settings and Resources
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(tidyverse)
library(RedditExtractoR)

# Data Import and Cleaning
# find the URL from rstats using the new to sort and set the month period so the data is from at least a month's worth of posts
rstats_urls <- find_thread_urls(
  subreddit = "rstats",
  sort_by = "new",
  period = "month"
)

# download the post content and take the metadata needed for the tibble later
rstats_content <- get_thread_content(
  urls = rstats_urls$url
)

# only keep post, scores, and comments in the tibble because they are attributes
# Then i rename them to match post, upvotes, and comments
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
# show the output
rstats_plot


# Analysis
# calculate correlations, degree of freedome, p values for the relationship between upvotes and comments
rstats_cor <- cor.test(
  x = rstats_tbl$upvotes,
  y = rstats_tbl$comments
)
# show the output
rstats_cor

# Publication
# The correlation between upvotes and comments was r(288) = .55, p = .00. This test was statistically significant. 
# pull out the correlation coefficient, p values, and degree of freedom to set up for later publication sentence 
cor_value <- unname(rstats_cor$estimate)
df_value <- unname(rstats_cor$parameter)
p_value <- rstats_cor$p.value

# make sure the correlation coefficients round to two decimals and have no leading zero, so it would be .55 instead of 0.55
cor_text <- sprintf("%.2f", cor_value)
cor_text <- sub("^0", "", cor_text)
cor_text <- sub("^-0", "-.", cor_text)

# make sure the p value round to two decimals and no leading zero
p_text <- sprintf("%.2f", p_value)
p_text <- sub("^0", "", p_text)

# depend on whether p value is below 0.05 or not, the publication sentence will show "was" or "was not"
sig_text <- ifelse(
  test = p_value < .05,
  yes = "was",
  no = "was not"
)

# below is to output a line of text in the console using this template following the assignment instruction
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

# print the publicaion sentence in the console
cat(publication_text, "\n")


