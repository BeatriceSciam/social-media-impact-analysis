social_media<- read.csv('Social_media_impact_on_life.csv',
                        sep=',', stringsAsFactors = TRUE, na.strings =c('NA', 'NaN'))

social_media <- subset(social_media, select=-Student_ID)

summary(social_media)

social_media$Sleep_Duration_Hours <- ifelse(social_media$Sleep_Duration_Hours>=7 , 1, 0)

MISSING DATA
sapply(social_media, function(x)(sum(is.na(x))))

library(mice)

md.pattern(social_media, rotate.names = TRUE) #Plot dei missing data


vars_num <- c("Academic_Performance_GPA", "Perceived_Stress_Score", 
              "Daily_Usage_Hours", "Sleep_Duration_Hours", "Age")

set.seed(123)
imp <- mice(social_media[, vars_num], m = 1, method = 'pmm', printFlag = FALSE)

social_media[, vars_num] <- complete(imp)
social_media[, vars_num]

cat("Valori NA rimanenti nel dataset:", sum(is.na(social_media)), "\n")
sapply(social_media, function(x)(sum(is.na(x))))

social_media$Late_Night_Usage <- as.factor(social_media$Late_Night_Usage)
social_media$Social_Comparison_Frequency <- as.factor(social_media$Social_Comparison_Frequency)
social_media$Overall_Impact <- as.factor(social_media$Overall_Impact)

TARGET DISTRIBUTION
table(social_media$Sleep_Duration_Hours); prop.table(table(social_media$Sleep_Duration_Hours))

ZERO VARIANCE
library(funModeling); library(dplyr)
status <- df_status(social_media, print_results = FALSE)
status %>% dplyr::select(variable, type, unique, q_na) %>% arrange(type, -unique)
sapply(Filter(is.factor, social_media), function(x) min(table(x))) 

CORRELATION
library(PerformanceAnalytics); library(mctest)
num <- social_media %>% dplyr::select(Age, Daily_Usage_Hours, Weekend_Extra_Hours,
                               Sleep_Quality_Score, Perceived_Stress_Score, Mental_Health_Index,
                               Academic_Performance_GPA)

imcdiag(lm(as.numeric(social_media$Sleep_Duration_Hours) ~ as.matrix(num)))     # TOL e VIF
# eliminate una variabile per volta, partendo dalla TOL più bassa - tutti vif minori di 5
# daily usage hours mental health hanno tol sotto a 0.3, togliamo prima daily usage hours che ha valore più basso


num2 <- social_media %>% dplyr::select(Age, Weekend_Extra_Hours,
                                      Sleep_Quality_Score, Perceived_Stress_Score, Daily_Usage_Hours,
                                      Academic_Performance_GPA)

imcdiag(lm(as.numeric(social_media$Sleep_Duration_Hours) ~ as.matrix(num2)))


# 3b) qualitative: chi quadro normalizzato (>0.8 = problema)
fac <- social_media %>% dplyr::select(Gender, Academic_Level, Primary_Platform, Device_Type,
                               Late_Night_Usage, Social_Comparison_Frequency, Overall_Impact)
cn <- function(a, b){ t <- table(a, b); chisq.test(t)$statistic / (sum(t) * min(dim(t) - 1)) }
combn(names(fac), 2, function(p) data.frame(v1 = p[1], v2 = p[2],
                                            chi_norm = round(cn(fac[[p[1]]], fac[[p[2]]]), 3)), simplify = FALSE) |> bind_rows()

SEPARATION CHECK
par(mfrow = c(2, 2))
boxplot(Mental_Health_Index ~ Sleep_Duration_Hours, data = social_media)   
boxplot(Perceived_Stress_Score ~ Sleep_Duration_Hours, data = social_media)
boxplot(Sleep_Quality_Score ~ Sleep_Duration_Hours, data = social_media)
boxplot(Daily_Usage_Hours ~ Sleep_Duration_Hours, data = social_media)

par(mfrow = c(2, 2))
boxplot(Age ~ Sleep_Duration_Hours, data = social_media)  
boxplot(Weekend_Extra_Hours ~ Sleep_Duration_Hours, data = social_media)  
boxplot(Academic_Performance_GPA ~ Sleep_Duration_Hours, data = social_media)
par(mfrow = c(1, 1))

quantile(
  social_media$Daily_Usage_Hours[social_media$Sleep_Duration_Hours == 0])
quantile(social_media$Daily_Usage_Hours[social_media$Sleep_Duration_Hours == 1])

table(social_media$Social_Comparison_Frequency, social_media$Sleep_Duration_Hours)  
table(social_media$Overall_Impact, social_media$Sleep_Duration_Hours) 
table(social_media$Late_Night_Usage, social_media$Sleep_Duration_Hours)
table(social_media$Gender, social_media$Sleep_Duration_Hours)
table(social_media$Academic_Level, social_media$Sleep_Duration_Hours)
table(social_media$Primary_Platform, social_media$Sleep_Duration_Hours)
table(social_media$Device_Type, social_media$Sleep_Duration_Hours)

MODELS
model_1 <- glm(Sleep_Duration_Hours ~  Gender + Age+Academic_Level+ Daily_Usage_Hours, data = social_media, family = binomial)
model_2 <- glm(Sleep_Duration_Hours ~  Late_Night_Usage + Daily_Usage_Hours +Age+Weekend_Extra_Hours+Academic_Performance_GPA+
                 Social_Comparison_Frequency + Primary_Platform + Academic_Level + Gender+Perceived_Stress_Score+Device_Type,
               data = social_media, family = binomial)
summary(model_2)
anova(model_1, model_2, test = "LRT") #meglio il 2


model_3 <- glm(Sleep_Duration_Hours ~  Perceived_Stress_Score +Daily_Usage_Hours+Gender+Academic_Performance_GPA,
               data = social_media, family = binomial)
summary(model_3)

ODDS RATIO
round(exp(cbind(OR = coef(model_3), confint(model_3))), 2)
library(coefplot); coefplot(model_3, intercept = FALSE)
library(forestmodel); print(forest_model(model_3))

FIT
null <- glm(Sleep_Duration_Hours ~ 1, data = social_media, family = binomial)
R2  <-  1 - model_3$deviance / null$deviance   
R2
AIC(model_2, model_3)
BIC(model_2, model_3)

CONFUSION MATRIX AND ACCURACY
social_media$p <- predict(model_3, social_media, type = "response")
social_media$yhat <- ifelse(social_media$p > 0.5, 1, 0)
t <- table(observed = social_media$Sleep_Duration_Hours, predicted = social_media$yhat)
t 
acc <-  sum(diag(t)) / sum(t) 
acc                
err  <- 1- acc
err
