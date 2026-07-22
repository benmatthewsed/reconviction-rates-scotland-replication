library(DasGuptR)
library(here)
library(tidyverse)
library(rsample)
 library(furrr)

set.seed(as.numeric(as.Date("2026/05/27")))

scot_reconv <- readRDS(here::here("01_data", "combined_reconvictions.rds"))


# exploding data ---------------------------------------------------------


scot_reconv_long <- 
  scot_reconv |> 
  mutate(not_reconvicted = number_of_offenders - number_reconvicted) |> 
  select(year, age, gender, not_reconvicted, number_reconvicted) |> 
  pivot_longer(not_reconvicted:number_reconvicted, names_to = "reconvicted", values_to = "n") |> 
  mutate(n = as.integer(n)) |>
  uncount(n) # this takes the n column and explodes the data using the counts
# of people convicted and not reconvicted


n_draws <- 1000

uncount_split <- function(splits){
  
  rsample::analysis(splits) |> 
    ungroup() |> 
    count(year, age, gender, reconvicted) |> # this is the opposite of uncount()
    pivot_wider(names_from = "reconvicted", # this gets the data back in the
                values_from = "n") |> # right shape for dgnpop
    mutate(number_of_offenders = not_reconvicted + number_reconvicted,
           prevalence = number_reconvicted / number_of_offenders)
  
}


draws <- 
scot_reconv_long |> 
  group_by(year) |> # we bootstrap within years - this keeps the sizes of the reconviction cohorts the same
  rsample::bootstraps(times = n_draws) |> 
  mutate(agg_data = map(splits, uncount_split,
  .progress = TRUE)) |> 
  select(-splits) # splits is very large in memory

 saveRDS(draws, here::here("04_results",
                    "all_years_decomp_bootstrap_draws-1000.rds"))



# decomposition helper function ------------------------------------------

calc_dg <- function(d){
  # This just wraps the standard dgnpop call for the reconvictions data
  dgnpop(d,
          pop = "year", 
          factors = c("prevalence"),
          id_vars = c("gender","age"),
          crossclassified = "number_of_offenders")  # this helps keep track of the results
  
}

# set up parallel processing
# 10 cores in this machine, 12 logical processors
 
 # took about 8 hours
 
 plan(multisession, workers = 9)
 

 draws <- 
 draws|> 
   mutate(results = future_map(agg_data, calc_dg,
   .progress = TRUE))

 saveRDS(draws, here::here("04_results",
                    "all_years_decomp_bootstrap_results-full-1000.rds"))





# looping through each year ----------------------------------------------

years_df <- 
 scot_reconv |> 
   select(year) |> 
   distinct() |> 
   filter(year != "2020-21") |> 
   mutate(year_int = as.integer(str_sub(year, 1, 4))) |> 
   filter(year_int <= 2014) |> 
   select(-year_int)

 years_df <- 
 years_df |> 
   mutate(res = map(year, ~ dg_table(pop1 = .x, pop2 = "2020-21", dgo = scot_res) |> 
                      rownames_to_column()))


loop_dg_table <- function(dgo_df, years_df){

 years_df |> 
   mutate(res = map(year, ~ dg_table(pop1 = .x, pop2 = "2020-21", dgo = dgo_df) |> 
                      rownames_to_column()))

}

loop_draws <- 
draws |> 
  mutate(loop_res = map(results, ~ loop_dg_table(.x, years_df = years_df),
.progress = TRUE)) |> 
  select(-agg_data, -results)



saveRDS(loop_draws, here::here("04_results",
                    "all_years_decomp_bootstrap_results-year-loop-1000.rds"))

