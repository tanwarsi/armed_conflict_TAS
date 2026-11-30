library(tidyverse)
library(here)
library(plm)
library(texreg)
library(modelsummary)
library(pagedown)
library(boot)


##############Load in final_data file
processed_data <- here("data", "processed")
final_data <- read.csv(
              file.path(processed_data, "final_data.csv"), 
              header = TRUE)

###############creating data sets
data2017<- final_data |>
  filter(year==2017)  |>
  filter(!is.na(maternal_mortality))

data2017I<- final_data |>
  filter(year==2017)  |>
  filter(!is.na(infant_mortality))

data2017N<- final_data |>
  filter(year==2017)  |>
  filter(!is.na(neonatal_mortality))

data2017U<- final_data |>
  filter(year==2017)  |>
  filter(!is.na(under5_mortality))

###############median difference for maternal mortality
data2017 |>
  group_by(armed_conflict) |>
  summarise(n = n(),
            median.maternal_mortality = median(maternal_mortality, na.rm = T))

###############difference in medians for maternal mortality
obs.med.diff <- median(data2017[data2017$armed_conflict == 1,]$maternal_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$maternal_mortality, na.rm = f)
obs.med.diff


###################bootstrapping for matmort
set.seed(2024)
get_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$maternal_mortality, sample_data$armed_conflict, FUN = median, na.rm = TRUE)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}

bootout <- boot(data2017, statistic = get_median_diff, strata = data2017$armed_conflict, R = 1000) #strata= --> allows fot resampling WITHIN each straa
names(bootout)
sd(bootout$t)#bootstrap SD estimate
bootout #126.5 11.6835    64.04347
head(bootout$t)


###################bootstrapping for other vars##########################


#universal bootstrap funtion
get_median_diff2 <- function(data, indices, outcome) {
  sample_data <- data[indices, ]
  group_meds <- tapply(
    sample_data[[outcome]],
    sample_data$armed_conflict,
    median,
    na.rm = TRUE
  )
  unname(group_meds["1"] - group_meds["0"])
}

bootout_infant <- boot(data2017I,
                        statistic = get_median_diff2, strata = data2017I$armed_conflict,
                        R = 1000,
                        outcome = "infant_mortality"
                      )
bootout_neonatal <- boot(data2017N,
                        statistic = get_median_diff2, strata = data2017N$armed_conflict,
                        R = 1000,
                        outcome = "neonatal_mortality"
                      )
bootout_under5 <- boot(data2017U,
                        statistic = get_median_diff2, strata = data2017U$armed_conflict,
                        R = 1000,
                        outcome = "under5_mortality"
                      )

###############Calculate 95% CIs
#for maternal mortality
boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))
boot.ci(boot.out = bootout_infant, conf = 0.95, type = c("basic", "perc", "bca"))
boot.ci(boot.out = bootout_neonatal, conf = 0.95, type = c("basic", "perc", "bca"))
boot.ci(boot.out = bootout_under5, conf = 0.95, type = c("basic", "perc", "bca"))
