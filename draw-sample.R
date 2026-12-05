library(tidyverse)
library(v2v)
chat <- twitch_chat()
set.seed(313)
coding_sample <- chat %>%
group_by(channel) %>%
slice_sample(n = 30) %>%
ungroup()
nrow(coding_sample)
write_csv(coding_sample, "data/coding-sample.csv")


coding_sample %>% count(size_group)

library(tidyverse)
library(v2v)

coding_sample <- read_csv("data/coding-sample.csv", show_col_types = FALSE)
streams <- twitch_streams()

channel_size <- streams %>%
  group_by(channel) %>%
  summarize(
    avg_viewers = mean(viewers, na.rm = TRUE),
    n_snapshots = n()
  ) %>%
  mutate(avg_viewers = if_else(is.nan(avg_viewers), NA_real_, avg_viewers))

  median_viewers <- median(channel_size$avg_viewers, na.rm = TRUE)
median_viewers

channel_size <- channel_size %>%
  mutate(
    size_code = case_when(
      is.na(avg_viewers)            ~ 9,
      avg_viewers < median_viewers  ~ 1,
      avg_viewers >= median_viewers ~ 2
    ),
    size_group = case_when(
      size_code == 1 ~ "smaller",
      size_code == 2 ~ "larger",
      TRUE           ~ "no viewer data"
    )
  )

  channel_size %>%
  arrange(size_group, desc(avg_viewers)) %>%
  select(size_group, channel, avg_viewers, n_snapshots) %>%
  print(n = 50)

channel_size %>% count(size_group)
