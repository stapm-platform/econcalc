library(curl)
library(readxl)
library(data.table)
library(lubridate)
library(magrittr)

######################
###### MESAS #########

### download data direct from ONS

temp <- tempfile()
url <- "https://www.publichealthscotland.scot/media/13691/mesas-monitoring-report-2022-alcohol-sales.xlsx"
temp <- curl_download(url=url, destfile=temp, quiet=FALSE, mode="wb")

price_on_s <- "B43:AD52"
price_off_s <- "AF43:BH52"

units_on_s <- "B30:AD39"
units_off_s <- "AF30:BH39"

sheets = c("England & Wales data","Scotland data")
labels = c("England & Wales", "Scotland")

for (s in 1:length(sheets)){

  ############################
  ### PRICE PER UNIT DATA ####

  price_off <- readxl::read_excel(temp,
                                  sheet = sheets[s],
                                  range = price_off_s) %>% setDT

  price_on  <- readxl::read_excel(temp,
                                  sheet = sheets[s],
                                  range = price_on_s) %>% setDT


  setnames(price_off, "£ per unit of alcohol", "prod")
  setnames(price_on,  "£ per unit of alcohol", "prod")

  price_off[prod %in% "Spirits", product := "off_spirits"]
  price_off[prod %in% "RTDs", product := "off_rtds"]
  price_off[prod %in% c("Fortified Wines","Wine"), product := "off_wine"]
  price_off[prod %in% c("Cider","Perry"), product := "off_cider"]
  price_off[prod %in% "Beer", product := "off_beer"]

  price_on[prod %in% "Spirits", product := "on_spirits"]
  price_on[prod %in% "RTDs", product := "on_rtds"]
  price_on[prod %in% c("Fortified Wines","Wine"), product := "on_wine"]
  price_on[prod %in% c("Cider","Perry"), product := "on_cider"]
  price_on[prod %in% "Beer", product := "on_beer"]

  price_off <- price_off[!(prod %in% c("Total","Other"))]
  price_on <- price_on[!(prod %in% c("Total","Other"))]

  price <- rbindlist(list(price_off, price_on))

  price[, c("1994","1995","#...4","#...5","#...6","#...7") := NULL]


  price <- melt(price, id.vars = c("prod","product"), value.name = "price_per_unit", variable.name = "year")
  price[, price_per_unit := as.numeric(price_per_unit)]
  price[, year := as.numeric(as.character(year))]

  price <- price[year >= 2000, ]

  ###################
  ### UNITS DATA ####

  units_off <- readxl::read_excel(temp,
                                  sheet = sheets[s],
                                  range = units_off_s) %>% setDT

  units_on  <- readxl::read_excel(temp,
                                  sheet = sheets[s],
                                  range = units_on_s) %>% setDT


  setnames(units_off, "Units per adult", "prod")
  setnames(units_on,  "Units per adult", "prod")

  units_off[prod %in% "Spirits", product := "off_spirits"]
  units_off[prod %in% "RTDs", product := "off_rtds"]
  units_off[prod %in% c("Fortified Wines","Wine"), product := "off_wine"]
  units_off[prod %in% c("Cider","Perry"), product := "off_cider"]
  units_off[prod %in% "Beer", product := "off_beer"]

  units_on[prod %in% "Spirits", product := "on_spirits"]
  units_on[prod %in% "RTDs", product := "on_rtds"]
  units_on[prod %in% c("Fortified Wines","Wine"), product := "on_wine"]
  units_on[prod %in% c("Cider","Perry"), product := "on_cider"]
  units_on[prod %in% "Beer", product := "on_beer"]

  units_off <- units_off[!(prod %in% c("Total","Other"))]
  units_on <- units_on[!(prod %in% c("Total","Other"))]

  units <- rbindlist(list(units_off, units_on))

  units[, c("1994","1995","#...4","#...5","#...6","#...7") := NULL]


  units <- melt(units, id.vars = c("prod","product"), value.name = "units", variable.name = "year")
  units[, units := as.numeric(units)]
  units[, year := as.numeric(as.character(year))]

  units[, country := labels[s]]

  units <- units[year >= 2000, ]

  ####################################
  #### Merge units and price data

  data <- merge(price, units, by = c("prod","product","year"))

  data[, country := labels[s]]

  if (s == 1){

    price_and_consumption <- copy(data)
  } else {

    price_and_consumption <- rbindlist(list(price_and_consumption, data))
  }

  rm(price, units, data)


}

############################
## Collapse by product #####

mesas <- price_and_consumption[, .(price_per_unit = weighted.mean(price_per_unit, na.rm = TRUE),
                                   units_per_adult = sum(units)),
                                               by = c("country","year","product")]


#########################################
#### Read in population figures #########


pop_data <- read_excel(temp, range="B4:D28", sheet = "Population data", col_names = TRUE) %>% setDT()
setnames(pop_data, "...1", "year")

pop_data <- melt(pop_data, id.vars = "year", variable.name = "country", value.name = "population")
pop_data <- pop_data[year >= 2000,]

### proportion of drinkers

prop_data <- read_excel(temp, range="C32:D54", sheet = "Population data", col_names = TRUE) %>% setDT()
prop_data[, year := 1:dim(prop_data)[1] + 1999]


prop_data <- melt(prop_data, id.vars = "year", variable.name = "country", value.name = "prop_drinkers")

###

data <- merge(pop_data, prop_data, by = c("year","country"), sort = F)
data[, prop_drinkers := prop_drinkers/100]

mesas <- merge(mesas, data, by = c("year","country"), sort = F)

mesas[, units := units_per_adult * population]

usethis::use_data(mesas, overwrite = TRUE)
