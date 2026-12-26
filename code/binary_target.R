social_media<- read.csv('Social_media_impact_on_life.csv',
                        sep=',', stringsAsFactors = TRUE, na.strings =c('NA', 'NaN'))

social_media <- subset(social_media, select=-Student_ID)

summary(social_media)

social_media$Sleep_Duration_Hours <- ifelse(social_media$Sleep_Duration_Hours>=7 , 1, 0)
