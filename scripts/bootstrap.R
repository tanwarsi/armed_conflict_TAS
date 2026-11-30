library(tidyverse)
library(here)
library(plm)
library(texreg)
library(modelsummary)
library(pagedown)
library(boot)
library(gt)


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
obs.med.diff <- median(data2017[data2017$armed_conflict == 1,]$maternal_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$maternal_mortality, na.rm = f)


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
bootout#126.5 11.6835    64.04347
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
matmor_ci<-boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))
infantmor_ci <-boot.ci(boot.out = bootout_infant, conf = 0.95, type = c("basic", "perc", "bca"))
neonatalmor_ci <-boot.ci(boot.out = bootout_neonatal, conf = 0.95, type = c("basic", "perc", "bca"))
under5mor_ci <- boot.ci(boot.out = bootout_under5, conf = 0.95, type = c("basic", "perc", "bca"))

matmor_ci
############Put results into a table
#save outputs as R objects to use later
save(
  matmor_ci, infantmor_ci, neonatalmor_ci, under5mor_ci,
  file = here("output", "table_3_boot.RData")
)


# Create a simple data frame
data = data.frame(
  Statistic = c("Maternal Mortality", "Infant Mortality", "Neonatal Mortality", "Under 5 mortlaity"),
  median_difference= c(matmor_ci$t0, infantmor_ci$t0, neonatalmor_ci$t0, under5mor_ci$t0),

  ci_lower_basic = c(matmor_ci$basic[,4], infantmor_ci$basic[,4], neonatalmor_ci$basic[,4], under5mor_ci$basic[,4]),
  ci_upper_basic = c(matmor_ci$basic[,5], infantmor_ci$basic[,5], neonatalmor_ci$basic[,5], under5mor_ci$basic[,5]),
 
  ci_lower_percent = c(matmor_ci$percent[,4], infantmor_ci$percent[,4], neonatalmor_ci$percent[,4], under5mor_ci$percent[,4]),
  ci_upper_percent = c(matmor_ci$percent[,5], infantmor_ci$percent[,5], neonatalmor_ci$percent[,5], under5mor_ci$percent[,5]),
 
  ci_lower_bca = c(matmor_ci$bca[,4], infantmor_ci$bca[,4], neonatalmor_ci$bca[,4], under5mor_ci$bca[,4]),
  ci_upper_bca = c(matmor_ci$bca[,5], infantmor_ci$bca[,5], neonatalmor_ci$bca[,5], under5mor_ci$bca[,5]),

   check.names = FALSE

)

# print table and save as pdf
data |>
  gt() |>
  cols_label(median_difference = "Median Difference",
            ci_lower_basic = "Lower Limit (Basic)",
             ci_upper_basic = "Upper Limit (Basic)",
             ci_lower_percent = "Lower Limit (Percent)",
             ci_upper_percent = "Upper Limit (Percent)",
             ci_lower_bca = "Lower Limit (BCa)",
             ci_upper_bca = "Lower Limit (BCa)") |>
  tab_caption(caption = md("**Table 3:** 95% CIs of Difference of Medians "))|> 
  tab_source_note(
   source_note = "Note: Data shown is th 95% bootstrap confidence intervals for the differences in medians of the armed conflict variable compared to maternal mortality, infant mortality, under-5 mortality, and neonatal mortality by armed conflict using 2017 data from Jawad et. al. Basic bootstrap CIs, percentile bootstrap CIs, Bias-corrected and accelerated (BCa) bootstrap CIs are shown."
  )|>
  fmt_number(
    columns = where(is.numeric),
    decimals = 2
  )|>
  gt::tab_options(table.width = gt::pct(100)) |>
  gt::cols_width(gt::everything() ~ gt::px(120)) |>
  gtsave(
  "output/table_3.pdf",
)
