
library(data.table)
library(ggplot2)

### calculate the upshift factor between modelled and reported hmrc duty receipts 2017-2020

model <- readRDS("calculate revenue upshift/modelled duties.rds")
hmrc <- readRDS("calculate revenue upshift/hmrc duties.rds")

data <- merge(model,hmrc, by = c("prod","year"), sort = F, all = T)

setnames(data, 
         c("total_duty.x","total_duty.y"),
         c("duty_modelled","duty_observed"))

## calc upshift 

data[, upshift := duty_observed/duty_modelled]
data[, prod := factor(prod,
                      levels = c("beer","cider","wine","spirits","FM_cigs","RYO_tob"))]

ggplot(data) +
  aes(x = year, y = upshift, color = prod) +
  geom_line() +
  theme_minimal() +
  theme(legend.position = "bottom")

## table 

table <- data[,c("prod","year","upshift")]

table[, upshift := round(upshift,3)]

table <- dcast(table,
               prod ~ year)

write.csv(table,"calculate revenue upshift/estimated upshifts.csv")