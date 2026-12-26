social_media_impact_on_life<- read.csv('Social_media_impact_on_life.csv',
                        sep=',', stringsAsFactors = TRUE, na.strings =c('NA', 'NaN'))
summary(social_media_impact_on_life)
str(social_media_impact_on_life)

social_media_impact_on_life$Late_Night_Usage<-ifelse(as.character(social_media_impact_on_life$Late_Night_Usage) %in% c("True", "TRUE", "1"), 1, 0)

