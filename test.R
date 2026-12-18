library(v2v)           # the course package; the tests below are plain R
library(effectsize)    # cramers_v(), cohens_d(), eta_squared(): how big each result is
options(scipen = 10)  # long numbers such as timestamps print in full; p-values keep the usual form



library(tidyverse)
library(v2v)
library(effectsize)

options(scipen = 10)

analysis <- read_csv("data/coding-sample-codes.csv") %>%
  transmute(
    channel_size = factor(`channel size`),
    self_disclosure = factor(`self-disclosure`)
  )

glimpse(analysis)


counts <- xtabs(channel_size + self_disclosure, data = analysis)   # the two categories from the settings block
sum(counts)                                     # N: the messages the test used
chi <- chisq.test(counts)
chi
cramers_v(counts, adjust = FALSE)

# Create a contingency table
table(analysis$channel_size, analysis$self_disclosure)


chi$expected

library(tidyverse)     # tables and charts
library(v2v)           # theme_v2v() and the course palette
options(scipen = 10)  # long numbers such as timestamps print in full; p-values keep the usual form

analysis <- read_csv("data/coding-sample-codes.csv")  # the table worksheet 1 saved
dir.create("figures", showWarnings = FALSE)

  analysis %>%
  count(`channel size`, `self-disclosure`) %>%
  group_by(`channel size`) %>%
  mutate(percent = round(100 * n / sum(n), 1))

analysis %>%
  filter(`self-disclosure` == 1) %>%
  count(`disclosure type`)

fig_band_disclosure

fig_band_disclosure <- analysis %>%
  filter(!is.na(`self-disclosure`)) %>%
  ggplot(aes(x = factor(`channel size`), fill = factor(`self-disclosure`))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_x_discrete(labels = c("1" = "Smaller", "2" = "Larger")) +
  labs(title = "Self-disclosure within each channel size",
       x = "Channel size",
       y = "Share of messages",
       fill = "Self-disclosure",
       caption = "Source: v2v Twitch corpus, Nov. 18 to 24, 2018. N = 1,330.") +
  theme_minimal()

fig_band_disclosure

ggsave("figures/self-disclosure-by-channel-size.png",
       fig_band_disclosure, width = 8, height = 5, dpi = 300)

fig_disclosure_type <- analysis %>%
  filter(`disclosure type` != 0,
         !is.na(`disclosure type`),
         !is.na(`channel size`)) %>%
  ggplot(aes(x = factor(`channel size`),
             fill = factor(`disclosure type`))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_x_discrete(labels = c("1" = "Smaller", "2" = "Larger")) +
  scale_fill_discrete(
    labels = c(
      "1" = "Age",
      "2" = "Gender",
      "3" = "Location",
      "4" = "Job",
      "5" = "Education",
      "6" = "Medical history",
      "7" = "Personal experiences",
      "8" = "Other personal facts"
    )
  ) +
  labs(title = "Types of Self-Disclosure by Channel Size",
       x = "Channel Size",
       y = "Percentage of Disclosures",
       fill = "Disclosure Type",
       caption = "Source: v2v Twitch corpus, Nov. 18 to 24, 2018. 5 self-disclosing messages.") +
  theme_minimal()

fig_disclosure_type

ggsave("figures/disclosure-type-by-channel-size.png",
       fig_disclosure_type, width = 8, height = 5, dpi = 300)
