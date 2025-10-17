library(curl)
library(readxl)
library(data.table)
library(lubridate)
library(magrittr)
library(readODS)
library(ggplot2)

#########################################
## Read in duty receipts from gov.uk ####

### year vector to collapse the data to annual

year_vec <- c(rep(1999,9), rep(2000,12), rep(2001,12), rep(2002,12), rep(2003,12),
              rep(2004,12), rep(2005,12), rep(2006,12), rep(2007,12), rep(2008,12),
              rep(2009,12), rep(2010,12), rep(2011,12), rep(2012,12), rep(2013,12),
              rep(2014,12), rep(2015,12), rep(2016,12), rep(2017,12), rep(2018,12),
              rep(2019,12), rep(2020,12), rep(2021,12), rep(2022,12), rep(2023,7))

### National archives up to 2023

spirits   <- readODS::read_ods("data-raw/Alc_Tabs_Jul_23.ods", sheet = "Spirits_Duty_tables", range = "A57:J349", col_names = TRUE) %>% setDT
beer      <- readODS::read_ods("data-raw/Alc_Tabs_Jul_23.ods", sheet = "Beer_Duty_and_Cider_Duty_tables", range = "A58:K350", col_names = TRUE) %>% setDT
cider     <- readODS::read_ods("data-raw/Alc_Tabs_Jul_23.ods", sheet = "Beer_Duty_and_Cider_Duty_tables", range = "A58:K350", col_names = TRUE) %>% setDT
wine      <- readODS::read_ods("data-raw/Alc_Tabs_Jul_23.ods", sheet = "Wine_Duty_(wine)_tables", range = "A58:J350", col_names = TRUE) %>% setDT

spirits <- spirits[, c("Table 3c. Spirits Duty receipts and spirits production and clearances statistics by month",
                       "Total Spirits Duty receipts (pounds million)")]
setnames(spirits, names(spirits), c("year","total_duty"))
spirits[, prod := "spirits"]
spirits[, year := year_vec]

beer <- beer[, c("Table 4c. Beer Duty and Cider Duty receipts clearances and production statistics by month",
                 "Total Beer Duty receipts (pounds million)")]
setnames(beer, names(beer), c("year","total_duty"))
beer[, prod := "beer"]
beer[, year := year_vec]

cider <- cider[, c("Table 4c. Beer Duty and Cider Duty receipts clearances and production statistics by month",
                   "Total Cider Duty receipts (pounds million)")]
setnames(cider, names(cider), c("year","total_duty"))
cider[, prod := "cider"]
cider[, year := year_vec]

wine <- wine[, c("Table 1c. Wine Duty receipts and wine clearances data by month",
                 "Total Wine Duty receipts (pounds million)")]
setnames(wine, names(wine), c("year","total_duty"))
wine[, prod := "wine"]
wine[, year := year_vec]

hmrc_duty_receipts <- rbindlist(list(beer, cider, wine, spirits))
hmrc_duty_receipts[, total_duty := total_duty*1000000]

rm(year_vec, beer, cider, wine, spirits)

########################################################
### Add post July 2024 data

year_vec <- c(rep(2023,5), rep(2024,12))

### August 2025 Alcohol Bulletin

spirits   <- readODS::read_ods("data-raw/Alcohol_Tables_Aug25.ods", sheet = "Spirits", range = "A22:K39", col_names = TRUE) %>% setDT
beer      <- readODS::read_ods("data-raw/Alcohol_Tables_Aug25.ods", sheet = "Beer"   , range = "A23:P40", col_names = TRUE) %>% setDT
cider     <- readODS::read_ods("data-raw/Alcohol_Tables_Aug25.ods", sheet = "Cider"  , range = "A21:K38", col_names = TRUE) %>% setDT
wine      <- readODS::read_ods("data-raw/Alcohol_Tables_Aug25.ods", sheet = "Wine"   , range = "A20:I37", col_names = TRUE) %>% setDT

spirits <- spirits[, c("Table 5c. Alcohol Duty receipts from spirits, and spirits production and clearances statistics by month",
                       "Total Alcohol Duty receipts from spirits (pounds million)")]
setnames(spirits, names(spirits), c("year","total_duty"))
spirits[, prod := "spirits"]
spirits[, year := year_vec]

beer <- beer[, c("Table 1c. Alcohol Duty receipts from beer, and beer production and clearances statistics by month",
                 "Total Alcohol Duty receipts from beer (pounds million)")]
setnames(beer, names(beer), c("year","total_duty"))
beer[, prod := "beer"]
beer[, year := year_vec]

cider <- cider[, c("Table 2c. Alcohol Duty receipts from cider, and cider clearances statistics by month",
                   "Total Alcohol Duty receipts from cider (pounds million)")]
setnames(cider, names(cider), c("year","total_duty"))
cider[, prod := "cider"]
cider[, year := year_vec]

wine <- wine[, c("Table 3c. Alcohol Duty receipts from wine and other fermented products, and wine clearances statistics by month",
                 "Total Alcohol Duty receipts from wine and other fermented products (pounds million)")]
setnames(wine, names(wine), c("year","total_duty"))
wine[, prod := "wine"]
wine[, year := year_vec]

hmrc_duty_receipts2 <- rbindlist(list(beer, cider, wine, spirits))
hmrc_duty_receipts2[, total_duty := total_duty*1000000]

rm(year_vec, beer, cider, wine, spirits)

############################################
#### Bind together and aggregate to annual #

hmrc_duty_receipts <- rbindlist(list(hmrc_duty_receipts, hmrc_duty_receipts2))
rm(hmrc_duty_receipts2)

hmrc_duty_receipts <- hmrc_duty_receipts[, .(total_duty = sum(total_duty)), by = c("prod","year")]
hmrc_duty_receipts <- hmrc_duty_receipts[order(prod,year),]

usethis::use_data(hmrc_duty_receipts, overwrite = TRUE)

ggplot(hmrc_duty_receipts) +
  aes(x = year, y = total_duty/1000000000, colour = prod, shape = prod) +
  geom_line(linewidth = 1) +
  geom_point() +
  theme_minimal() +
  scale_color_manual(values = c("#ffc000","#00b050","#00b0f0","#7030a0")) +
  scale_y_continuous(labels = scales::dollar_format(prefix = "£", suffix = "bn")) +
  labs(y = "", x = "", color = "product", shape = "product")


infl <- pricepol::inflation[,c("year","rpi")]

base <- as.numeric(infl[year == 2024, "rpi"])

infl[, rpi := (base/rpi)]

merge <- merge(hmrc_duty_receipts, infl, by = "year", all.x = TRUE)
merge <- merge[year >= 2015]

merge[, total_duty_real := total_duty * rpi]

ggplot(merge) +
  aes(x = year, y = total_duty_real/1000000000, colour = prod, shape = prod) +
  geom_line(linewidth = 1) +
  geom_point() +
  theme_minimal() +
  scale_color_manual(values = c("#ffc000","#00b050","#00b0f0","#7030a0")) +
  scale_y_continuous(breaks = seq(0,6,0.5), minor_breaks = NULL, labels = scales::dollar_format(prefix = "£", suffix = "bn")) +
  scale_x_continuous(breaks = 2015:2024, minor_breaks = NULL) +
  labs(y = "", x = "", color = "product", shape = "product")
