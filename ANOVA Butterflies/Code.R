dat <- read.csv("data/butterflies.csv")
library(ggplot2)

dat$MaternalHost = paste0(dat$MaternalHost, "M")
dat$LarvalHost = paste0(dat$LarvalHost, "L")

#How the growth rate of larvae is affected by the larval and maternal host plants
Growth_rate <- lm( dat$GrowthRate ~ dat$LarvalHost*dat$MaternalHost)
anova(Growth_rate)
summary(Growth_rate)

#Checking for normal residuals: they are normally distributed
hist(residuals(Growth_rate), xlab="", las=1)

#Getting means
means_GrowthRate <- tapply(dat$GrowthRate, list(dat$MaternalHost, dat$LarvalHost), mean)
means_GrowthRate


#Code for getting an interaction plot for Growth rate and larval/maternal host plant
ggplot(GrowthRate,
  data = dat, 
  mapping = aes(x = LarvalHost, y = GrowthRate, colour = MaternalHost, group = MaternalHost)
  ) +
  stat_summary(fun.y = mean, geom = "point") +
  stat_summary(fun.y = mean, geom = "line")+
  labs (x = "Larval Host", y = "Growth rate")
ggsave("GrowthRate.png")

#How the Development time of larvae is affected by the larval and maternal host plants
Development_time <- lm( dat$DevelopmentTime ~ dat$LarvalHost*dat$MaternalHost)
anova(Development_time)
summary(Development_time)

#Checking for normal residuals: they are normally distributed
hist(residuals(Development_time), xlab="", las=1)

#Getting means
means_DevelopmentTime = tapply(dat$DevelopmentTime, list(dat$MaternalHost, dat$LarvalHost), mean)
means_DevelopmentTime

#Code for getting an interaction plot for development time and larval/maternal host plant
ggplot(DevelopmentTime,
  data = dat, 
  mapping = aes(x = LarvalHost, y = DevelopmentTime, colour = MaternalHost, group = MaternalHost)
) +
  stat_summary(fun.y = mean, geom = "point") +
  stat_summary(fun.y = mean, geom = "line")+
  labs (x = "Larval Host", y = "Development Time (days)")
ggsave("DevelopmentTime.png")

#How the Adult weight of larvae is affected by the larval and maternal host plants
Adult_weight <- lm( dat$AdultWeight ~ dat$LarvalHost*dat$MaternalHost)

anova(Adult_weight)
summary(Adult_weight)

#Checking for normal residuals: they are normally distributed
hist(residuals(Adult_weight), xlab="", las=1)

#Getting means
means_AdultWeight <- tapply(dat$AdultWeight, list(dat$MaternalHost, dat$LarvalHost), mean)
means_AdultWeight

#Code for getting an interaction plot for adult weight and larval/maternal host plant
ggplot(AdultWeight,
  data = dat, 
  mapping = aes(x = LarvalHost, y = AdultWeight, colour = MaternalHost, group = MaternalHost)
) +
  stat_summary(fun.y = mean, geom = "point") +
  stat_summary(fun.y = mean, geom = "line")+
  labs (x = "Larval Host", y = "Adult weight (g)")
ggsave("AdultWeight.png")
