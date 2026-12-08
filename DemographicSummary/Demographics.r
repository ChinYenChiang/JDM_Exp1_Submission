# Summaries use only the 120 approved records retained in the public demographic file.
x <- read.csv('DemographicData/prolific_export_de-identification.csv', check.names = FALSE)
x$Age <- as.numeric(x$Age)
summary <- data.frame(N = nrow(x), mean_age = mean(x$Age), sd_age = sd(x$Age),
                      min_age = min(x$Age), max_age = max(x$Age))

if(!dir.exists("DemographicSummary/tables")) {
    dir.create("DemographicSummary/tables")
}
write.csv(summary, 'DemographicSummary/tables/demographics_age.csv', row.names = FALSE)
write.csv(as.data.frame(table(x$Sex)), 'DemographicSummary/tables/demographics_sex.csv', row.names = FALSE)
write.csv(as.data.frame(table(x[['Country of residence']])), 'DemographicSummary/tables/demographics_residence.csv', row.names = FALSE)
