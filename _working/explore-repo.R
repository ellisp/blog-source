library(tidyverse)

f <- list.files(here("_site"), recursive = TRUE, full.names = TRUE, all.files = TRUE)
length(f)                                  # must be under 20,000

tibble(f, fs = file.size(f) / 2^20) |> 
    arrange(desc(fs))


http://127.0.0.1:4000/img/0114-plague-deaths.gif
