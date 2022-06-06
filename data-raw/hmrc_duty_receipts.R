### The purpose of this code is to construct aggregate price and consumption data for
### alcohol products to use in aggregate analyses. It uses the data files:

# 1) mesas-monitoring-report-2021-alcohol-sales.xlsx    - MESAS (from line 16)
# 2) 2021_Jul_Alc_Tabs.xlsx                             - Alcohol bulletin (from line 390)

library(data.table)
library(readxl)
library(plyr)

path <- "data-raw/"
min_yr <- 2017
max_yr <- 2019

##########################################################################
############ READ IN CLEARANCES AND TOTAL DUTIES DATA  ###################

## read in duties for calendar years 2016-2020

spirits  <- readxl::read_excel(paste0(path,"2021_Alcohol_Tables_Spirits",".xlsx"))
beer     <- readxl::read_excel(paste0(path,"2021_Alcohol_Tables_Beer",".xlsx"))
cider    <- readxl::read_excel(paste0(path,"2021_Alcohol_Tables_Cider",".xlsx"))
wine     <- readxl::read_excel(paste0(path,"2021_Alcohol_Tables_Wine",".xlsx"))

## spirits

setDT(spirits)
spirits <- spirits[,c(1,9)]
setnames(spirits, names(spirits), c("year","total_duty"))
spirits <- spirits[year %in% min_yr:max_yr,]
spirits[, prod := "spirits"]

## beer

setDT(beer)
beer <- beer[,c(1,9)]
setnames(beer, names(beer), c("year","total_duty"))
beer <- beer[year %in% min_yr:max_yr,]
beer[, prod := "beer"]

## cider

setDT(cider)
cider <- cider[,c(1,3)]
setnames(cider, names(cider), c("year","total_duty"))
cider <- cider[year %in% min_yr:max_yr,]
cider[, prod := "cider"]

## wine

setDT(wine)
wine <- wine[,c(1,9)]
setnames(wine, names(wine), c("year","total_duty"))
wine <- wine[year %in% min_yr:max_yr,]
wine[, prod := "wine"]


## COMBINE DUTIES DATA ##

alcohol_duty <- rbindlist(list(beer, cider, wine, spirits))
rm(beer,cider,wine,spirits)


###################################
#### TOBACCO ######################

### Tobacco bulletin data: https://www.gov.uk/government/statistics/tobacco-bulletin
### Tobacco CPI: https://www.ons.gov.uk/economy/inflationandpriceindices/timeseries/d7cb/mm23
### Cigarette 20-pack price: https://www.ons.gov.uk/economy/inflationandpriceindices/timeseries/czmp

file <- "2021_JUL_Tobacco_Tables"

receipts <- "Table_1_receipts"
clear    <- "Table_2_clearances"

range_r <- "A55:D65"
range_c <- "A55:D65"

receipts_data <- readxl::read_excel(paste0(path,file,".xlsx"),
                                    sheet = receipts,
                                    range = range_r,
                                    col_names = FALSE)


r_fm <- receipts_data[,1:2]

setnames(r_fm, names(r_fm), c("year","fm_duty_mn"))


r_ryo <- receipts_data[,c(1,4)]

setnames(r_ryo, names(r_ryo), c("year","ryo_duty_mn"))

############### Combine

tobacco_duty <- merge(r_fm, r_ryo, by = "year")
setDT(tobacco_duty)

tobacco_duty <- melt(tobacco_duty,
                     id.vars = "year",
                     value.name = "total_duty",
                     variable.name = "prod")

tobacco_duty[prod == "fm_duty_mn", prod := "FM_cigs" ]
tobacco_duty[prod == "ryo_duty_mn", prod := "RYO_tob" ]

tobacco_duty <- tobacco_duty[year %in% min_yr:max_yr,]


duties <- rbindlist(list(alcohol_duty, tobacco_duty), use.names = TRUE)

### Adjust to country level using the disaggregation of duties produced by
### HMRC. Source:
 ## https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/853118/Disaggregated_tax_and_NICs_receipts_-_methodological_note.pdf


########## Spirits

duties[year == 2017 & prod == "spirits", eng_prop := 0.80]
duties[year == 2018 & prod == "spirits", eng_prop := 0.809]
duties[year == 2019 & prod == "spirits", eng_prop := 0.809]

duties[year == 2017 & prod == "spirits", scot_prop := 0.125]
duties[year == 2018 & prod == "spirits", scot_prop := 0.115]
duties[year == 2019 & prod == "spirits", scot_prop := 0.115]

duties[year == 2017 & prod == "spirits", wales_prop := 0.037]
duties[year == 2018 & prod == "spirits", wales_prop := 0.038]
duties[year == 2019 & prod == "spirits", wales_prop := 0.038]

duties[year == 2017 & prod == "spirits", ni_prop := 0.038]
duties[year == 2018 & prod == "spirits", ni_prop := 0.038]
duties[year == 2019 & prod == "spirits", ni_prop := 0.038]

########## Beer

duties[year == 2017 & prod == "beer", eng_prop := 0.865]
duties[year == 2018 & prod == "beer", eng_prop := 0.870]
duties[year == 2019 & prod == "beer", eng_prop := 0.870]

duties[year == 2017 & prod == "beer", scot_prop := 0.066]
duties[year == 2018 & prod == "beer", scot_prop := 0.064]
duties[year == 2019 & prod == "beer", scot_prop := 0.064]

duties[year == 2017 & prod == "beer", wales_prop := 0.040]
duties[year == 2018 & prod == "beer", wales_prop := 0.041]
duties[year == 2019 & prod == "beer", wales_prop := 0.041]

duties[year == 2017 & prod == "beer", ni_prop := 0.029]
duties[year == 2018 & prod == "beer", ni_prop := 0.025]
duties[year == 2019 & prod == "beer", ni_prop := 0.025]

########## Wine

duties[year == 2017 & prod == "wine", eng_prop := 0.852]
duties[year == 2018 & prod == "wine", eng_prop := 0.855]
duties[year == 2019 & prod == "wine", eng_prop := 0.855]

duties[year == 2017 & prod == "wine", scot_prop := 0.082]
duties[year == 2018 & prod == "wine", scot_prop := 0.079]
duties[year == 2019 & prod == "wine", scot_prop := 0.079]

duties[year == 2017 & prod == "wine", wales_prop := 0.042]
duties[year == 2018 & prod == "wine", wales_prop := 0.042]
duties[year == 2019 & prod == "wine", wales_prop := 0.042]

duties[year == 2017 & prod == "wine", ni_prop := 0.024]
duties[year == 2018 & prod == "wine", ni_prop := 0.024]
duties[year == 2019 & prod == "wine", ni_prop := 0.024]

########## cider

duties[year == 2017 & prod == "cider", eng_prop := 0.842]
duties[year == 2018 & prod == "cider", eng_prop := 0.845]
duties[year == 2019 & prod == "cider", eng_prop := 0.845]

duties[year == 2017 & prod == "cider", scot_prop := 0.071]
duties[year == 2018 & prod == "cider", scot_prop := 0.077]
duties[year == 2019 & prod == "cider", scot_prop := 0.077]

duties[year == 2017 & prod == "cider", wales_prop := 0.064]
duties[year == 2018 & prod == "cider", wales_prop := 0.061]
duties[year == 2019 & prod == "cider", wales_prop := 0.061]

duties[year == 2017 & prod == "cider", ni_prop := 0.022]
duties[year == 2018 & prod == "cider", ni_prop := 0.017]
duties[year == 2019 & prod == "cider", ni_prop := 0.017]

########## Tobacco (assume same percentage for both tobacco)

duties[year == 2017 & prod %in% c("FM_cigs","RYO_tob"), eng_prop := 0.775]
duties[year == 2018 & prod %in% c("FM_cigs","RYO_tob"), eng_prop := 0.766]
duties[year == 2019 & prod %in% c("FM_cigs","RYO_tob"), eng_prop := 0.766]

duties[year == 2017 & prod %in% c("FM_cigs","RYO_tob"), scot_prop := 0.114]
duties[year == 2018 & prod %in% c("FM_cigs","RYO_tob"), scot_prop := 0.116]
duties[year == 2019 & prod %in% c("FM_cigs","RYO_tob"), scot_prop := 0.116]

duties[year == 2017 & prod %in% c("FM_cigs","RYO_tob"), wales_prop := 0.054]
duties[year == 2018 & prod %in% c("FM_cigs","RYO_tob"), wales_prop := 0.058]
duties[year == 2019 & prod %in% c("FM_cigs","RYO_tob"), wales_prop := 0.058]

duties[year == 2017 & prod %in% c("FM_cigs","RYO_tob"), ni_prop := 0.057]
duties[year == 2018 & prod %in% c("FM_cigs","RYO_tob"), ni_prop := 0.059]
duties[year == 2019 & prod %in% c("FM_cigs","RYO_tob"), ni_prop := 0.059]

hmrc_duty_receipts <- copy(duties)

usethis::use_data(hmrc_duty_receipts, overwrite = TRUE)
