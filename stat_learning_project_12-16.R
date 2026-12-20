library(ggplot2)
library(rpart) 
library(rpart.plot)
library(ranger)
library(pROC)

set.seed(4890)

data = read.csv("/Users/dliu/Downloads/Stat Final Project/stat486_nlsy97_employment.csv")

head(data)
dim(data)
str(data)
summary(data)

##data cleanuip
#check missing values and duplicates
colSums(is.na(data))
round(colMeans(is.na(data)) * 100, 2)
sum(duplicated(data))
sum(duplicated(data$ID))

#convert categorical variables
categorical = c("sex", "race", "intact", "region_age17",
                "urban_rural_age17", "hsprog",
                "peers_aspiration_college", "tchgood",
                "schsafe", "marstat_age17")

data[categorical] = lapply(data[categorical], as.factor)

predictors = c("sex", "age97", "race", "father_educ_years",
               "mother_educ_years", "parinc", "intact",
               "sibsz", "region_age17", "urban_rural_age17",
               "asvab_mv_pct", "grades8th", "hsprog", "gpa",
               "peers_aspiration_college", "delinq", "tchgood",
               "schsafe", "marstat_age17", "res_children_age17")

#separate datasets, data1 for first question and data2 for 2nd
data1 = data[, c("compcoll_age25", predictors)]
data2 = data[, c("prop_Unemployed", "compcoll_age25", predictors)]

##exploratory data analysis - can add more to this if we want?

#college completion frequency & proportion
table(data1$compcoll_age25)
prop.table(table(data1$compcoll_age25))

sum(!is.na(data2$prop_Unemployed))
sum(is.na(data2$prop_Unemployed))
mean(is.na(data2$prop_Unemployed))
summary(data2$prop_Unemployed)
mean(data2$prop_Unemployed, na.rm = TRUE)
sd(data2$prop_Unemployed, na.rm = TRUE)
median(data2$prop_Unemployed, na.rm = TRUE)
max(data2$prop_Unemployed, na.rm = TRUE)
sum(data2$prop_Unemployed == 0, na.rm = TRUE)
mean(data2$prop_Unemployed == 0, na.rm = TRUE)

#mean unemployment by college completion
aggregate(prop_Unemployed ~ compcoll_age25, data = data2, FUN = mean)

#college completion distributino
ggplot(data1, aes(x = factor(compcoll_age25))) +
  geom_bar() +
  labs(title = "College Completion by Age 25",
       x = "College Completion (0 = No, 1 = Yes)",
       y = "Number of Individuals")

#unemployment distribution
ggplot(data2, aes(x = prop_Unemployed)) +
  geom_histogram(bins = 30) +
  labs(title = "Distribution of Unemployment Proportion",
       x = "Proportion of Weeks Unemployed",
       y = "Number of Individuals")

#unemployment distribution by college completion
ggplot(data2, aes(x = factor(compcoll_age25), y = prop_Unemployed)) +
  geom_boxplot() +
  labs(title = "Unemployment by College Completion Status",
       x = "College Completion (0 = No, 1 = Yes)",
       y = "Proportion of Weeks Unemployed")

#total observed weeks (calculated from data, not data2)
week_cols = grep("^weeks_", names(data), value = TRUE)
prop_cols = grep("^prop_", names(data), value = TRUE)

sum(rowSums(is.na(data[, prop_cols])) == 5)
data$total_weeks = rowSums(data[, week_cols])
mean(data$total_weeks, na.rm = TRUE)
median(data$total_weeks, na.rm = TRUE)
range(data$total_weeks, na.rm = TRUE)

#complete case deletion check
cc_na = complete.cases(data[, predictors])
sum(cc_na)
mean(cc_na)

cc = cc_na &
  !(data$region_age17 %in% c("Non-interview", "Outside U.S.", "Invalid Skip")) &
  !(data$urban_rural_age17 %in% c("Non-interview", "Unknown", "Invalid Skip", "Outside U.S."))
sum(cc)
mean(cc)
mean(data$compcoll_age25[cc])
mean(data$compcoll_age25[!cc])

#informative missingness checks
mean(is.na(data$father_educ_years))
tapply(is.na(data$father_educ_years), data$intact, mean)
mean(data$compcoll_age25[is.na(data$father_educ_years)])
mean(data$compcoll_age25[!is.na(data$father_educ_years)])

mean(is.na(data$asvab_mv_pct))
mean(data$compcoll_age25[is.na(data$asvab_mv_pct)])
mean(data$compcoll_age25[!is.na(data$asvab_mv_pct)])

#unemployment breakdown by college completion
data2$zero_unemp = as.numeric(data2$prop_Unemployed == 0)
aggregate(prop_Unemployed ~ compcoll_age25, data = data2, FUN = length)
aggregate(prop_Unemployed ~ compcoll_age25, data = data2, FUN = sd)
aggregate(prop_Unemployed ~ compcoll_age25, data = data2, FUN = median)
aggregate(zero_unemp ~ compcoll_age25, data = data2, FUN = mean)

#sample overview counts
length(unique(data$ID))
max(data$ID)
max(data$ID) - length(unique(data$ID))
table(data$sex)
range(data$DOB)
range(data$age97)

#q1 college completion characteristics - logistic regression?


#q2 unemployment college completion
