library(tidyverse)
library(janitor)
library (v2v)

as_numbers <- read_csv("data/coding-sample.csv", show_col_types = FALSE)

as_numbers %>%
  select(id) %>%
  head(3)

as_text <- read_csv(
  "data/coding-sample.csv",
  col_types = cols(.default = col_character())
)

as_text %>%
  select(id) %>%
  head(3)

coded <- read_csv("data/coding-sample.csv")

coded <- read_csv(
  "data/coding-sample.csv",
  col_types = cols(.default = col_character())
) %>%
  clean_names()

glimpse(coded)

pilot <- read_csv("data/pilot-pass1.csv", show_col_types = FALSE)
set.seed(313)

set.seed(313)
pilot <- coding_sample %>%
  slice_sample(n = 20) %>%
  select(id, channel, sender, message) %>%
  mutate(
    self_disclosure = NA_character_,
    disclosure_type = NA_character_
    )

write_csv(pilot, "data/pilot-pass1.csv")

pilot <- read_csv("data/pilot-pass1.csv", show_col_types = FALSE)

pass_1 <- read_csv(
  "data/pilot-pass1.csv",
  col_types = cols(.default = col_character())
) %>%
  select(id, self_disclosure, disclosure_type)

pass_2 <- read_csv(
  "data/pilot-pass2.csv",
  col_types = cols(.default = col_character())
) %>%
  select(id, self_disclosure, disclosure_type)

both_passes <- pass_1 %>%
  left_join(pass_2, by = join_by(id), suffix = c("_p1", "_p2"))

both_passes %>%
  filter(is.na(self_disclosure_p1) | is.na(self_disclosure_p2) |
         is.na(disclosure_type_p1) | is.na(disclosure_type_p2))

write_csv(both_passes, "data/pilot-both-passes.csv", na = "")

both_passes <- read_csv(
  "data/pilot-both-passes.csv",
  col_types = cols(.default = col_character())
)

glimpse(both_passes)

both_passes %>%
  count(self_disclosure_p1, self_disclosure_p2)

both_passes %>%
  summarize(
    items = n(),
    self_disclosure = mean(self_disclosure_p1 == self_disclosure_p2),
    disclosure_type = mean(disclosure_type_p1 == disclosure_type_p2)
  )

both_passes %>%
  filter(self_disclosure_p1 != self_disclosure_p2) %>%
  select(id, self_disclosure_p1, self_disclosure_p2)

both_passes %>%
  filter(disclosure_type_p1 != disclosure_type_p2) %>%
  select(id, disclosure_type_p1, disclosure_type_p2)

both_passes %>%
  select(self_disclosure_p1, self_disclosure_p2) %>%
  irr::kappa2()

both_passes %>%
  select(disclosure_type_p1, disclosure_type_p2) %>%
  irr::kappa2()

  self_disclosure_codes <- c("0", "1", "2")

self_disclosure_codes <- c("0", "1", "2")

both_passes %>%
  select(self_disclosure_p1, self_disclosure_p2) %>%
  mutate(self_disclosure_p1 = match(self_disclosure_p1, self_disclosure_codes)) %>%
  mutate(self_disclosure_p2 = match(self_disclosure_p2, self_disclosure_codes)) %>%
  t() %>%
  irr::kripp.alpha(method = "nominal")

  disclosure_type_codes <- c("0", "1", "2", "3", "4", "5", "6", "7", "8")

both_passes %>%
   select(disclosure_type_p1, disclosure_type_p2) %>%
  mutate(disclosure_type_p1 = match(disclosure_type_p1, disclosure_type_codes)) %>%
  mutate(disclosure_type_p2 = match(disclosure_type_p2, disclosure_type_codes)) %>%

  t() %>%
  irr::kripp.alpha(method = "nominal")
