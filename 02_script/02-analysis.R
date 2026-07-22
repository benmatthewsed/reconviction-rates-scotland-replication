# remotes::install_github("josiahpjking/DasGuptR@develop", force = TRUE)

library(DasGuptR)
library(readxl)
library(here)
library(tidyverse)
library(binom)
library(DescTools)

set.seed(as.numeric(as.Date("2026/05/27")))

scot_reconv <- readRDS(here::here("01_data", "combined_reconvictions.rds"))

# all years

 scot_res <- 
 dgnpop(scot_reconv,
          pop = "year", 
          factors = c("prevalence"),
          id_vars = c("gender","age"),
          crossclassified = "number_of_offenders")


 saveRDS(scot_res,
         here::here("04_results",
                    "scotland_decomposition-1997.rds"))

