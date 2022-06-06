
#### Obtain control arm B from EconCalc

index_year <- 2017
min_age <- 16
root <- "30_outputs/"
label <- "SYNTAX"
label2 <- "_run0_1perc"

# The simulated individual-level consumption data
sim_data <- stapmr::ReadSim(root = root, label = label, label2 = label2, two_arms = TRUE,
                            keep_vars = c("ran_id", "sex", "imd_quintile", "income5cat", "age", "time_since_quit", "year",
                                          "smk.state", "cigs_per_day", "units_FM_cigs", "units_RYO_tob", "weekmean",
                                          "units_off_beer", "units_off_cider", "units_off_wine", "units_off_spirits",
                                          "units_off_rtds", "units_on_beer", "units_on_cider", "units_on_wine",
                                          "units_on_spirits", "units_on_rtds"))
# Population size
baseline_population_size <- nrow(sim_data[year == index_year & arm == "control"])

# Scaling factor to years lived to scale back up to actual population size
act_pop_size <- sum(stapmr::pop_counts[year == index_year & age %in% min_age:89, N])
pop_prop <- act_pop_size / baseline_population_size

rm(sim_data)
gc()
#####################################################
### EconCalc to get total duty in the control arm ###

## read 
memory.limit(20000)

# Read data
econ_calc_read_data <- stapmr::EconCalc_read(root = root, label = label, label2 = label2, two_arms = TRUE)

# Sum data
econ_calc_sum_data <- stapmr::EconCalc_sum(root = root, label = label, label2 = label2, two_arms = TRUE,
                                           simdata = econ_calc_read_data, pop_prop = pop_prop, 
                                           strat_vars = NULL)

# Combine data - summarise at 12 product level 

econ_calc_data <- stapmr::EconCalc_combine(data = econ_calc_sum_data, 
                                           two_arms = TRUE, 
                                           n_tob_prods = 2, 
                                           n_alc_prods = 10, 
                                           strat_vars = NULL)

econ_calc_data <- econ_calc_data[year %in% 2017:2020 & arm == "control",]

# sum duties over 6 products

econ_calc_data[product %in% c("off_beer","on_beer"), prod := "beer"]
econ_calc_data[product %in% c("off_cider","on_cider"), prod := "cider"]
econ_calc_data[product %in% c("off_wine","on_wine"), prod := "wine"]
econ_calc_data[product %in% c("off_spirits","on_spirits",
                              "off_rtds","on_rtds"), prod := "spirits"]
econ_calc_data[product %in% c("FM_cigs"), prod := "FM_cigs"]
econ_calc_data[product %in% c("RYO_tob"), prod := "RYO_tob"]

econ_calc_data <- econ_calc_data[, .(total_duty = sum(tot_duty_annual + tot_avt_annual + tot_met_annual)),
                                 by = c("prod","year")]

## save

saveRDS(econ_calc_data,"calculate revenue upshift/modelled duties.rds")