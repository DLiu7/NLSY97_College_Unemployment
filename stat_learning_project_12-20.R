library(ggplot2)
library(rpart) 
library(rpart.plot)
library(ranger)
library(pROC)

set.seed(4890)

#data = read.csv("D:/Programming Portfolio/Stat Learning/Project/stat486_nlsy97_employment.csv")
#data = read.csv("C:/Users/notch/Downloads/Stat 486 Project/stat486_nlsy97_employment.csv")
#set the working directory to the project folder (Session > Set Working Directory > To Source File Location)
data = read.csv("stat486_nlsy97_employment.csv")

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

#q1 college completion characteristics - logistic regression
#data preparation
data1 = data[, c("compcoll_age25", predictors)]

invalid_labels = c("Invalid Skip", "Non-interview", "Unknown", "")

for (v in predictors) {
  if (is.character(data1[[v]]) || is.factor(data1[[v]])) {
    data1[[v]][data1[[v]] %in% invalid_labels] = NA
  }
}

data1 = data1[!is.na(data1$compcoll_age25), ]

#training and testing split
train_index = sample(1:nrow(data1), size = floor(0.8 * nrow(data1)))
train = data1[train_index, ]
test = data1[-train_index, ]

#missing data handling
for (v in predictors) {
  
  if (is.numeric(train[[v]])) {
    
    train[[paste0(v, "_missing")]] = as.integer(is.na(train[[v]]))
    test[[paste0(v, "_missing")]] = as.integer(is.na(test[[v]]))
    
    train[[v]][is.na(train[[v]])] = 0
    test[[v]][is.na(test[[v]])] = 0
    
  } else {
    
    levels_v = sort(unique(as.character(train[[v]][!is.na(train[[v]])])))
    
    train[[v]] = factor(train[[v]], levels = levels_v)
    test[[v]] = factor(test[[v]], levels = levels_v)
    
    train[[paste0(v, "_missing")]] = as.integer(is.na(train[[v]]))
    test[[paste0(v, "_missing")]] = as.integer(is.na(test[[v]]))
    
    for (lev in levels_v[-1]) {
      name = paste0(v, "__", make.names(lev))
      
      train[[name]] = as.integer(!is.na(train[[v]]) & train[[v]] == lev)
      test[[name]] = as.integer(!is.na(test[[v]]) & test[[v]] == lev)
    }
    
    train[[v]] = NULL
    test[[v]] = NULL
  }
}

X_train = train[, setdiff(names(train), "compcoll_age25")]

keep = sapply(X_train, function(x) sd(x) > 0)
X_train = X_train[, keep, drop = FALSE]

X_centered = scale(X_train, center = TRUE, scale = FALSE)
qr_result = qr(X_centered)

keep = sort(qr_result$pivot[seq_len(qr_result$rank)])
selected = names(X_train)[keep]

train = train[, c("compcoll_age25", selected)]
test = test[, c("compcoll_age25", selected)]

#verify preprocessing
#dim(train)
#dim(test)
#sum(is.na(train))
#sum(is.na(test))

#logistic regression
logistic_model = glm(compcoll_age25 ~ ., data = train,
                     family = binomial)

summary(logistic_model)
exp(coef(logistic_model))

logistic_prob = predict(logistic_model, newdata = test,
                        type = "response")

logistic_pred = ifelse(logistic_prob >= 0.5, 1, 0)
logistic_accuracy = mean(logistic_pred == test$compcoll_age25)

logistic_roc = roc(test$compcoll_age25, logistic_prob,
                   levels = c(0, 1), direction = "<")

#random forest
rf_train = train
rf_train$compcoll_age25 = as.factor(rf_train$compcoll_age25)

rf_model = ranger(compcoll_age25 ~ ., data = rf_train,
                  probability = TRUE, num.trees = 500,
                  importance = "permutation", seed = 4890)

rf_prob = predict(rf_model, data = test)$predictions[, "1"]
rf_pred = ifelse(rf_prob >= 0.5, 1, 0)
rf_accuracy = mean(rf_pred == test$compcoll_age25)

rf_roc = roc(test$compcoll_age25, rf_prob,
             levels = c(0, 1), direction = "<")

#confusion matrices
table(Predicted = logistic_pred, Actual = test$compcoll_age25)
table(Predicted = rf_pred, Actual = test$compcoll_age25)

#baseline accuracy
majority_class = names(which.max(table(train$compcoll_age25)))
baseline_accuracy = mean(test$compcoll_age25 == majority_class)

#model comparison
results = data.frame(
  Model = c("Baseline", "Logistic Regression", "Random Forest"),
  Accuracy = c(baseline_accuracy, logistic_accuracy, rf_accuracy),
  AUC = c(0.5, as.numeric(auc(logistic_roc)),
          as.numeric(auc(rf_roc)))
)

print(results)

#ROC curve comparison
plot(logistic_roc, col = "blue", lwd = 2,
     main = "ROC Curve Comparison", legacy.axes = TRUE)

plot(rf_roc, col = "red", lwd = 2, add = TRUE)

legend("bottomright",
       legend = c("Logistic Regression", "Random Forest"),
       col = c("blue", "red"), lwd = 2,
       cex = 0.8, inset = 0.03, bty = "n")

#Random forest variable importance
importance = sort(rf_model$variable.importance, decreasing = TRUE)
print(importance)

importance_df = data.frame(
  Predictor = names(head(importance, 10)),
  Importance = as.numeric(head(importance, 10))
)

ggplot(importance_df,
       aes(x = reorder(Predictor, Importance), y = Importance)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Random Forest Variable Importance",
       x = "Predictor",
       y = "Permutation Importance") +
  theme_minimal()

#q2 unemployment college completion
##outcome checks
#each prop_ column is its weeks_ column divided by the total of all five weeks_ columns
max(abs(data[, prop_cols] - data[, week_cols] / data$total_weeks), na.rm = TRUE)

#the data gives total weeks per status only; when the observation period starts and ends is not
#specified, so it may include weeks before or during college (a limitation for interpretation).
#observed weeks differ by birth cohort, which is adjusted for through age97
data$birth_year = as.integer(substr(data$DOB, 1, 4))
aggregate(total_weeks ~ birth_year, data = data, FUN = max)
aggregate(total_weeks ~ birth_year, data = data, FUN = median)

#observation length, short windows, and missing outcomes by treatment
aggregate(total_weeks ~ compcoll_age25, data = data, FUN = median)
tapply(data$total_weeks < 520, data$compcoll_age25, mean, na.rm = TRUE)
tapply(is.na(data$prop_Unemployed), data$compcoll_age25, mean)

#out of labor force weeks are in prop_Unemployed's denominator
aggregate(cbind(prop_Unemployed, prop_Out.of.labor.force) ~ compcoll_age25, data = data, FUN = mean)

#sensitivity outcome: unemployment rate among labor force weeks only
data$unemp_rate = data$weeks_Unemployed / (data$weeks_Unemployed + data$weeks_Employed)

##causal analysis: ATE of compcoll_age25 on prop_Unemployed
#estimates are causal effects only under consistency, conditional exchangeability given the
#covariates, positivity and no interference. These assumptions cannot be verified from the data,
#so the estimates are not definitive causal effects

#all 20 predictors are measured at or before age 17 (before treatment), so all are adjusted for
g2 = data[!is.na(data$prop_Unemployed),
          c("compcoll_age25", "prop_Unemployed", "unemp_rate", predictors)]

for (v in predictors) {
  if (is.character(g2[[v]]) || is.factor(g2[[v]])) {
    g2[[v]][g2[[v]] %in% invalid_labels] = NA
  }
}

#only 5 respondents are separated or divorced (the alphabetical reference level), so collapse to ever married
g2$marstat_age17 = ifelse(g2$marstat_age17 == "Never married", "Never married", "Ever married")

#same encoding as goal 1 (missing indicators + dummies) on the full sample. Mean imputation gives the
#same model fits as zero imputation but keeps the balance statistics interpretable
X = data.frame(row.names = seq_len(nrow(g2)))

for (v in predictors) {
  x = g2[[v]]
  X[[paste0(v, "_missing")]] = as.integer(is.na(x))

  if (is.numeric(x)) {
    X[[v]] = ifelse(is.na(x), mean(x, na.rm = TRUE), x)
  } else {
    levels_v = sort(unique(as.character(x[!is.na(x)])))
    for (lev in levels_v[-1]) {
      X[[paste0(v, "__", make.names(lev))]] = as.integer(!is.na(x) & x == lev)
    }
  }
}

#indicators held by fewer than 20 respondents (e.g. delinq missing: 11, all non-completers) cause
#separation in the propensity model, so those respondents are pooled with the reference group
rare = sapply(X, function(x) all(x %in% c(0, 1)) && min(sum(x), sum(1 - x)) < 20)
names(X)[rare]
X = X[, !rare]

qr_X = qr(scale(X, center = TRUE, scale = FALSE))
X = X[, sort(qr_X$pivot[seq_len(qr_X$rank)])]

covariates = names(X)
g2 = cbind(g2[, c("compcoll_age25", "prop_Unemployed", "unemp_rate")], X)
treated = g2$compcoll_age25 == 1

#propensity scores and ATE weights
ps_model = glm(reformulate(covariates, "compcoll_age25"), data = g2, family = binomial)
g2$ps = fitted(ps_model)
g2$w = ifelse(treated, 1 / g2$ps, 1 / (1 - g2$ps))

#overlap (positivity)
tapply(g2$ps, g2$compcoll_age25, summary)
mean(g2$ps < 0.1 | g2$ps > 0.9)

ggplot(g2, aes(x = ps, fill = factor(compcoll_age25))) +
  geom_density(alpha = 0.4) +
  labs(title = "Propensity Score Overlap",
       x = "Estimated P(College Completion | Covariates)",
       y = "Density", fill = "College Completion") +
  theme_minimal()

#weight distribution and effective sample size, full sample and with propensity scores in [0.1, 0.9]
trimmed = g2$ps >= 0.1 & g2$ps <= 0.9
tapply(g2$w, g2$compcoll_age25, summary)
tapply(g2$w, g2$compcoll_age25, function(w) sum(w)^2 / sum(w^2))
table(g2$compcoll_age25)
tapply(g2$w[trimmed], g2$compcoll_age25[trimmed], function(w) sum(w)^2 / sum(w^2))
table(g2$compcoll_age25[trimmed])

#covariate balance: standardized mean differences using the full sample's unweighted pooled SD
smd = function(w, keep = rep(TRUE, nrow(g2))) {
  t1 = treated & keep
  t0 = !treated & keep
  sapply(g2[, covariates], function(x)
    (weighted.mean(x[t1], w[t1]) - weighted.mean(x[t0], w[t0])) /
      sqrt((var(x[treated]) + var(x[!treated])) / 2))
}

balance = data.frame(Covariate = covariates,
                     Unweighted = smd(rep(1, nrow(g2))),
                     IPW = smd(g2$w),
                     IPW_trimmed = smd(g2$w, trimmed))
summary(abs(balance[, -1]))
colSums(abs(balance[, -1]) > 0.1)

balance_long = data.frame(Covariate = rep(covariates, 3),
                          Sample = rep(c("Unweighted", "IPW", "IPW, PS in [0.1, 0.9]"),
                                       each = length(covariates)),
                          SMD = abs(c(balance$Unweighted, balance$IPW, balance$IPW_trimmed)))

ggplot(balance_long, aes(x = SMD, y = reorder(Covariate, SMD), color = Sample)) +
  geom_point() +
  geom_vline(xintercept = 0.1, linetype = "dashed") +
  labs(title = "Covariate Balance Before and After Weighting",
       x = "Absolute Standardized Mean Difference", y = NULL) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))

#unadjusted, g-computation and IPW estimates. trim drops units with extreme propensity scores,
#which changes the estimand to the ATE in the trimmed (overlap) population
estimate_ate = function(d, y, trim = 0) {
  d = d[!is.na(d[[y]]), ]
  ps = fitted(glm(reformulate(covariates, "compcoll_age25"), data = d, family = binomial))
  keep = ps >= trim & ps <= 1 - trim
  d = d[keep, ]
  ps = ps[keep]
  t1 = d$compcoll_age25 == 1

  #fractional logit: models a proportion in [0, 1] with many exact zeros, without transforming it
  outcome_model = glm(reformulate(c("compcoll_age25", covariates), y),
                      data = d, family = quasibinomial)
  d1 = d
  d1$compcoll_age25 = 1
  d0 = d
  d0$compcoll_age25 = 0

  c(Unadjusted = mean(d[[y]][t1]) - mean(d[[y]][!t1]),
    "G-computation" = mean(predict(outcome_model, d1, type = "response") -
                             predict(outcome_model, d0, type = "response")),
    IPW = weighted.mean(d[[y]][t1], 1 / ps[t1]) - weighted.mean(d[[y]][!t1], 1 / (1 - ps[!t1])))
}

run_all = function(d) {
  c(estimate_ate(d, "prop_Unemployed"),
    estimate_ate(d, "prop_Unemployed", trim = 0.1),
    estimate_ate(d, "unemp_rate"))
}

estimates = run_all(g2)

#nonparametric bootstrap refits both models in every resample, so the CIs reflect their estimation.
#warnings come from glm fits in resamples where a rare dummy is constant or nearly separates
set.seed(4890)
B = 500
boot = suppressWarnings(replicate(B, run_all(g2[sample(nrow(g2), replace = TRUE), ])))

results2 = data.frame(
  Outcome = rep(c("prop_Unemployed",
                  "prop_Unemployed, PS in [0.1, 0.9]",
                  "Sensitivity: unemployed / labor force weeks"), each = 3),
  Method = names(estimates),
  Estimate = 100 * estimates,
  SE = 100 * apply(boot, 1, sd),
  Lower = 100 * apply(boot, 1, quantile, 0.025),
  Upper = 100 * apply(boot, 1, quantile, 0.975),
  N = rep(c(nrow(g2), sum(trimmed), sum(!is.na(g2$unemp_rate))), each = 3),
  row.names = NULL
)

#differences in percentage points (completers minus non-completers), 95% percentile bootstrap CIs
print(results2, digits = 3)

ggplot(results2, aes(x = Estimate, y = factor(Method, levels = rev(unique(Method))))) +
  geom_pointrange(aes(xmin = Lower, xmax = Upper)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ Outcome, ncol = 1) +
  labs(title = "Estimated Effect of College Completion by Age 25 on Unemployment",
       x = "Difference in Percentage Points (95% Bootstrap CI)", y = NULL) +
  theme_minimal()

##instrumental variable assessment
#only relevance can be checked with this data: likelihood ratio test for each candidate's columns
#in the propensity model. Independence and exclusion cannot be tested and are argued in the report
iv_candidates = c("father_educ_years", "mother_educ_years", "parinc", "sibsz",
                  "region_age17", "urban_rural_age17", "peers_aspiration_college", "age97")

t(sapply(iv_candidates, function(v) {
  reduced = glm(reformulate(covariates[!startsWith(covariates, v)], "compcoll_age25"),
                data = g2, family = binomial)
  unlist(anova(reduced, ps_model, test = "Chisq")[2, c("Df", "Deviance", "Pr(>Chi)")])
}))

##forest plot of the prop_Unemployed estimates for the report
forest = results2[results2$Outcome == "prop_Unemployed" |
                    (results2$Outcome == "prop_Unemployed, PS in [0.1, 0.9]" &
                       results2$Method != "Unadjusted"), ]

forest$Trimmed = forest$Outcome != "prop_Unemployed"
forest$Label = ifelse(forest$Method == "Unadjusted", "Unadjusted difference",
                      ifelse(forest$Trimmed, paste("Trimmed", forest$Method), forest$Method))
forest$Label = factor(forest$Label, levels = rev(forest$Label))
forest$Sample = ifelse(forest$Trimmed,
                       paste0("Trimmed sample, PS in [0.1, 0.9] (n = ", format(forest$N, big.mark = ","), ")"),
                       paste0("Full sample (n = ", format(forest$N, big.mark = ","), ")"))
forest$Sample = factor(forest$Sample, levels = unique(forest$Sample))
forest$CI_text = sprintf("%.2f (%.2f, %.2f)", forest$Estimate, forest$Lower, forest$Upper)

text_x = max(forest$Upper) + 0.25

forest_plot = ggplot(forest, aes(x = Estimate, y = Label, color = Sample, shape = Sample)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
  geom_pointrange(aes(xmin = Lower, xmax = Upper), size = 0.5, linewidth = 0.8) +
  geom_text(aes(x = text_x, label = CI_text), hjust = 0, color = "black", size = 3.5) +
  facet_wrap(~ Sample, ncol = 1, scales = "free_y", space = "free_y") +
  scale_color_manual(values = c("black", "#2166AC")) +
  scale_shape_manual(values = c(16, 15)) +
  scale_x_continuous(breaks = seq(floor(min(forest$Lower)), 0, 1),
                     limits = c(floor(min(forest$Lower)), text_x + 1.9)) +
  labs(x = "Difference in share of weeks unemployed (percentage points)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none",
        strip.text = element_text(hjust = 0, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(color = "black"))

forest_plot
#cairo writes the 300 DPI tag into the PNG so word processors insert it at the intended size
ggsave("causal_effect_estimates.png", forest_plot, width = 6.5, height = 3.4, dpi = 300, type = "cairo")
ggsave("causal_effect_estimates.pdf", forest_plot, width = 6.5, height = 3.4)
