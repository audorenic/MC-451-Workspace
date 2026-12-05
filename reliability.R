library(tidyverse) 
library(janitor) 
library (v2v) 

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