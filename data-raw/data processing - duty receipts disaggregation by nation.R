library(curl)
library(readxl)
library(data.table)
library(lubridate)
library(magrittr)
library(readODS)

################################################################################
### Disaggregate tax receipts by UK nation
#https://www.gov.uk/government/statistics/disaggregation-of-hmrc-tax-receipts

temp <- tempfile()
url <- "https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/853132/Disaggregated_tax_and_NICs_receipts_-_statistics_table.ods"
temp <- curl_download(url=url, destfile=temp, quiet=FALSE, mode="wb")

england       <- readODS::read_ods(temp, sheet = "Final_values", range = "A24:Z44") %>% setDT
wales         <- readODS::read_ods(temp, sheet = "Final_values", range = "A66:Z86") %>% setDT
scotland      <- readODS::read_ods(temp, sheet = "Final_values", range = "A108:Z128") %>% setDT
nireland      <- readODS::read_ods(temp, sheet = "Final_values", range = "A150:Z170") %>% setDT

england <- england[, c("England", "Tobacco duties", "Spirits duties", "Beer duties", "Wines duties", "Cider duties")]
wales   <- wales[, c("Wales", "Tobacco duties", "Spirits duties", "Beer duties", "Wines duties", "Cider duties")]
scotland <- scotland[, c("Scotland", "Tobacco duties", "Spirits duties", "Beer duties", "Wines duties", "Cider duties")]
nireland <- nireland[, c("Northern Ireland", "Tobacco duties", "Spirits duties", "Beer duties", "Wines duties", "Cider duties")]

setnames(england, "England", "year")
setnames(wales, "Wales", "year")
setnames(scotland, "Scotland", "year")
setnames(nireland, "Northern Ireland", "year")

england[, country := "england"]
wales[, country := "wales"]
scotland[, country := "scotland"]
nireland[, country := "nireland"]

england <- tail(england, 1)
wales <- tail(wales, 1)
scotland <- tail(scotland, 1)
nireland <- tail(nireland, 1)

props <- rbindlist(list(england, wales, scotland, nireland))
props[, year := NULL]

props <- melt(props, id.vars = "country", variable.name = "product", value.name = "prop")
props <- dcast(props, product ~ country)

props[product == "Tobacco duties", product := "tob_all"]
props[product == "Spirits duties", product := "spirits"]
props[product == "Beer duties", product := "beer"]
props[product == "Wines duties", product := "wine"]
props[product == "Cider duties", product := "cider"]



duty_disaggregation <- copy(props)


usethis::use_data(duty_disaggregation, overwrite = TRUE)
