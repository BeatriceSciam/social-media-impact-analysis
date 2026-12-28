#DATASET OVERVIEW
social_media_impact_on_life<- read.csv('Social_media_impact_on_life.csv',
                        sep=',', stringsAsFactors = TRUE, na.strings =c('NA', 'NaN'))
summary(social_media_impact_on_life)
str(social_media_impact_on_life)

hist(sm$Academic_Performance_GPA, breaks=50)
sum(sm$Academic_Performance_GPA==4) 

social_media_impact_on_life$Late_Night_Usage<-ifelse(as.character(social_media_impact_on_life$Late_Night_Usage) %in% c("True", "TRUE", "1"), 1, 0)


#MISSING DATA
sapply(social_media_impact_on_life, function(x)(sum(is.na(x))))
md.pattern(dataset_covariate, rotate.names = TRUE) 

sm<-social_media_impact_on_life[!is.na(social_media_impact_on_life$Academic_Performance_GPA),]  
#missing values deleted from target
       
model_0<-lm(Academic_Performance_GPA ~. -Student_ID -Overall_Impact , data=sm) 
model_0

ls(model_0)
model_0$terms
nome_covariate=attr(terms(model_0), "term.labels")
nome_covariate  

dataset_covariate=sm[,nome_covariate] 
dataset_covariate 

dati_imputati <- mice(dataset_covariate, m=1, maxit=20, meth='pmm', seed=500) #imputazione dei dati (lascio il default)
dati_imputati

#missing data imputation for Perceived_Stress_Score
library(mice)

dataset_completo <- complete(dati_imputati)
vars_con_na <- names(which(colSums(is.na(dataset_covariate)) > 0))

for (var in vars_con_na) {
  righe_na <- which(is.na(dataset_covariate[[var]]))
  valori_solo_imputati <- dataset_completo[righe_na, var]
  cat(paste0("\n---> Variabile: '", var, "' (Totale valori imputati: ", length(valori_solo_imputati), ")\n"))
  cat(" • MINIMO dei soli valori imputati :", min(valori_solo_imputati), "\n")
  cat(" • MASSIMO dei soli valori imputati:", max(valori_solo_imputati), "\n")
  cat(" • Riepilogo sintetico dei valori imputati:\n")
  print(summary(valori_solo_imputati))
}

densityplot(dati_imputati) 

dataset_imputato <- complete(dati_imputati,1) 
names(dataset_imputato)
sapply(dataset_imputato, function(x)(sum(is.na(x)))) 
dataset_completo=cbind(dataset_imputato, Academic_Performance_GPA=sm$Academic_Performance_GPA) 
dataset_completo


#COLLINEARITY
library(dplyr)
sm_var_numeriche <- dataset_completo[,nome_covariate]%>% dplyr::select_if(is.numeric) 
colnames(sm_var_numeriche) 

sm_var_fattore<- dataset_completo[,nome_covariate]%>% dplyr::select_if(is.factor) 
colnames(sm_var_fattore) 

library(corrplot)
cor_matrix <- cor(sm_var_numeriche, use = "complete.obs")
corrplot(cor_matrix) #Correlogramma

#high correlation between: MENTAL_HEALTH_INDEX - DAILY_USAGE_HOURS - PERCEIVED_STRESS_SCORE

colnames(dataset_completo)[ncol(dataset_completo)] <- "Academic_Performance_GPA" 

model_1 <- lm(Academic_Performance_GPA ~ ., data = dataset_completo)
summary(model_1)
drop1(model_1, test="F")

library(car)
vif <- vif(model_1) 
vif_df <- data.frame(vif)

if (ncol(vif_df) == 3)
  { vif_df$VIF_Unico <- (vif_df[, 3])^2 } else { (GVIF^1/df)
  vif_df$VIF_Unico <- vif_df[, 1]
}

vif_df$Tolleranza <- 1 / vif_df$VIF_Unico
vif_df$VIF<-vif_df$VIF_Unico


VIF <- vif_df[, c("Df", "VIF", "Tolleranza")]
VIF <- VIF[order(-VIF$VIF), ]
VIF

dataset_completo_2<- subset(dataset_completo, select = -Mental_Health_Index)
model_2<- lm(Academic_Performance_GPA ~ ., data = dataset_completo_2)
summary(model_2)

vif<- vif(model_2)
vif_df <- data.frame(vif)
if (ncol(vif_df) == 3)
{ vif_df$VIF_Unico <- (vif_df[, 3])^2 } else { (GVIF^1/df)
  vif_df$VIF_Unico <- vif_df[, 1]
}

vif_df$Tolleranza <- 1 / vif_df$VIF_Unico
vif_df$VIF<-vif_df$VIF_Unico

VIF_2 <- vif_df[, c("Df", "VIF", "Tolleranza")]
VIF_2 <- VIF_2[order(-VIF_2$VIF), ]
VIF_2 

sm_var_fattore_2 <- sm_var_fattore
sm_var_fattore_2$Late_Night_Usage <- as.factor(dataset_completo_2$Late_Night_Usage) 

#CHI SQUARE table
combos <- combn(ncol(sm_var_fattore_2), 2)
plyr::adply(combos, 2, function(x) {
  tab  <- table(sm_var_fattore_2[, x[1]], sm_var_fattore_2[, x[2]])
  test <- suppressWarnings(chisq.test(tab))
  n <- sum(tab)
  k <- min(nrow(tab) - 1, ncol(tab) - 1)
  data.frame(Row = colnames(sm_var_fattore_2)[x[1]], Column = colnames(sm_var_fattore_2)[x[2]],
             Chi.Square = round(test$statistic, 2), df = test$parameter,
             p.value = round(test$p.value, 3),
             Chi.norm = round(test$statistic / (n * k), 3))
}) 

#LINEARITY
library(MASS)
par(mfrow = c(2, 2))
plot(model_2)     
par(mfrow = c(1, 1))

#Y transformation
boxcox<-boxcox(model_2) 
lambda=boxcox$x[which.max(boxcox$y)]
lambda
lambda<-round(lambda, 2)

model_3_boxcox <- lm((Academic_Performance_GPA)^2 ~ ., data = dataset_completo_2)
summary(model_3_boxcox)

par(mfrow = c(2, 2))
plot(model_3_boxcox)
par(mfrow = c(1, 1))

library(lmtest)
resettest(model_2, power = 2:3, type = "fitted", data=dataset_completo_2)
resettest(model_3_boxcox, power = 2:3, type = "fitted", data=dataset_completo_2) #leggero miglioramento

boxplot(model_3_boxcox$residuals)
qqnorm(model_3_boxcox$residuals)
qqline(model_3_boxcox$residuals)

drop1(model_3_boxcox, test="F")

library(lmtest)
bptest(model_2)
library(car)
ncvTest(model_2)

library(lmtest)
bptest(model_3_boxcox)
library(car)
ncvTest(model_3_boxcox)
       
dataset_completo_quad<- dataset_completo_2
dataset_completo_quad$Academic_Performance_GPA <- (dataset_completo_quad$Academic_Performance_GPA)^2

#X transformation
#GAM
library(gam)
model_5_gam <- gam(  Academic_Performance_GPA ~ s(Daily_Usage_Hours) + s(Sleep_Duration_Hours) + s(Perceived_Stress_Score) + s(Age) +
                       Gender + Academic_Level +  Primary_Platform + Device_Type +Late_Night_Usage, 
                     data = dataset_completo_quad, family = gaussian())
summary(model_5_gam)

model_5_gam2 <- gam( Academic_Performance_GPA ~ s(Age) + s(Daily_Usage_Hours) +
    s(Weekend_Extra_Hours) + s(Sleep_Duration_Hours) +
    s(Perceived_Stress_Score) + Sleep_Quality_Score +   
    Gender + Academic_Level + Primary_Platform + Device_Type +
    Late_Night_Usage + Social_Comparison_Frequency,
  data = dataset_completo_quad, family=gaussian)
summary(model_5_gam2)

par(mfrow = c(2, 2))
plot(model_5_gam, se = TRUE, col = "blue", main = "Effetti Smooth GAM")
par(mfrow = c(1, 1))

gam.check(model_5_gam)

model_6_quad<- lm(  Academic_Performance_GPA ~  Daily_Usage_Hours + I(Daily_Usage_Hours^2) + 
                    Sleep_Duration_Hours + Perceived_Stress_Score + Gender, data = dataset_completo_quad)
 
summary(model_6_quad) 

resettest(model_6_quad) 

#MODEL SELECTION
library(MASS)
fit_start <- lm(
  Academic_Performance_GPA ~ Daily_Usage_Hours + I(Daily_Usage_Hours^2) + 
    Sleep_Duration_Hours + Perceived_Stress_Score + Gender + 
    Academic_Level + Primary_Platform + Device_Type + Late_Night_Usage, 
  data = dataset_completo_quad)

model_step_aic <- stepAIC(fit_start, direction = "both", trace = TRUE)

model_step_bic <- stepAIC(fit_start, direction = "both", k = log(nrow(dataset_completo_quad)), trace = TRUE)

summary(model_step_aic)
summary(model_step_bic)

AIC(model_step_aic, model_step_bic, model_6_quad)
BIC(model_step_aic, model_step_bic, model_6_quad)


#OUTLIERS DETECTION

library(car)
influencePlot(model_6_quad, main="Influence Plot")
distanze_cook<-data.frame(cooks.distance (model_6_quad))

cutoff <- 4/(( nrow (dataset_completo_quad) -length( model_6_quad$coefficients)-2))

punti_influenti <-dataset_completo_quad[distanze_cook>= cutoff,]
dataset_senza_outlier<-dataset_completo_quad[distanze_cook < cutoff, ]

model_7<-lm(  Academic_Performance_GPA ~  Daily_Usage_Hours + I(Daily_Usage_Hours^2) + 
            Sleep_Duration_Hours + Perceived_Stress_Score + Gender, data=dataset_senza_outlier ) 
model_7
summary(model_7)

boxplot(model_7$residuals)
qqnorm(model_7$residuals)
qqline(model_7$residuals)

resettest(model_6_quad)
resettest(model_7)


bptest(model_7)
ncvTest(model_7)

#ROBUST ERRORS
library(sandwich)
coeftest(model_7, vcov = vcovHC(model_7, type = "HC1")) #standard error robusti, le variabili sono significative tranne gender. decidiamos e toglierlo

#BOOSTRAP
library(car)
boot<-Boot(model_7, R=1999)
summary(boot)
Confint(boot, level=c(.95), type='perc')
hist(boot, legend='separate')
       
#FINAL CONCLUSIONS
par(mfrow = c(2, 2))
plot(model_7_centered)       
par(mfrow = c(1, 1))

plot(predict(model_7), resid(model_7))

library(car)
vif_7 <- vif(model_7)
vif_df_7 <- data.frame(vif_7)

if (ncol(vif_df_7) == 3) {
  vif_df_7$VIF_Unico <- (vif_df_7[, 3])^2
} else {
  vif_df_7$VIF_Unico <- vif_df_7[, 1]
}

vif_df_7$Tolleranza <- 1 / vif_df_7$VIF_Unico
vif_df_7$VIF <- vif_df_7$VIF_Unico

VIF_7 <- vif_df_7[, c("Df", "VIF", "Tolleranza")]
VIF_7 <- VIF_7[order(-VIF_7$VIF), ]
VIF_7 

       
dataset_senza_outlier$Daily_Usage_c <- dataset_senza_outlier$Daily_Usage_Hours - mean(dataset_senza_outlier$Daily_Usage_Hours)

model_7_centered <- lm(
  Academic_Performance_GPA ~ Daily_Usage_c + I(Daily_Usage_c^2) + 
    Sleep_Duration_Hours + Perceived_Stress_Score + Gender, 
  data = dataset_senza_outlier
) 

vif_7_c <- vif(model_7_centered)
vif_df_7_c <- data.frame(vif_7_c)

if (ncol(vif_df_7_c) == 3) {
  vif_df_7_c$VIF_Unico <- (vif_df_7_c[, 3])^2
} else {
  vif_df_7_c$VIF_Unico <- vif_df_7_c[, 1]
}

vif_df_7_c$Tolleranza <- 1 / vif_df_7_c$VIF_Unico
vif_df_7_c$VIF <- vif_df_7_c$VIF_Unico

VIF_7_centered <- vif_df_7_c[, c("Df", "VIF", "Tolleranza")]
VIF_7_centered <- VIF_7_centered[order(-VIF_7_centered$VIF), ]
VIF_7_centered
