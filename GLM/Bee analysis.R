dat = read.csv("Eulaema.csv")
head(dat)
library(MASS)
library(MuMIn)
library(ggplot2)

#Transformation of data to be mean centered for ease of analysis
dat$mceffort = dat$effort - mean(dat$effort, na.rm=T)
dat$mcMAP = dat$MAP - mean(dat$MAP, na.rm=T)
dat$MAT = dat$MAT/10
dat$mcMAT = dat$MAT - mean(dat$MAT, na.rm=T)

#The intercept is the mean of Eulaema_nigrita, to create a null model
intercept = rep(81.14045, times = 178)

#a bunch of different models with different variables that had an effect on the Eulaema_nigrita abundance
m0 = glm.nb(Eulaema_nigrita ~ intercept, data = dat)
m1 = glm.nb(Eulaema_nigrita ~ mceffort + mcMAP + forest. + mcMAT + mcaltitude, data = dat)
m2 = glm.nb(Eulaema_nigrita ~ mceffort*method + mcMAP + forest. + mcMAT + mcaltitude, data = dat)
m3 = glm.nb(Eulaema_nigrita ~ mceffort*method + mcMAP + forest. + mcaltitude, data = dat)
m4 = glm.nb(Eulaema_nigrita ~ mceffort*method + mcMAP + forest. + mcMAT, data = dat)
m5 = glm.nb(Eulaema_nigrita ~ mceffort*method + mcMAP + forest., data = dat)

#AIC Analysis to find the best fitting model
mlist = list(m0, m1, m2, m3, m4, m5)
AICTab = AIC(m0, m1, m2, m3, m4, m5)
AICTab$logLik = unlist(lapply(mlist, logLik))
AICTab = AICTab[order(AICTab$AIC, decreasing=F),]
AICTab$delta = round(AICTab$AIC - min(AICTab$AIC), 2)
lh = exp(-0.5*AICTab$delta)
AICTab$w = round(lh/sum(lh), 2)
AICTab

#The model I choose to use and the analysis 
m = glm.nb(Eulaema_nigrita ~ mceffort*method + mcMAP + forest. + mcMAT + mcaltitude, data = dat)
summary(m)
1- m$deviance/m$null.deviance
coefs = summary(m)$coef
exp(coefs[1,1])
exp(coefs[1,1] + coefs[6,1])
r.squaredGLMM(m)

#Creating variables to calculate y_hat with to make lines for graphs
newforest. = seq(min(dat$forest.), max(dat$forest.), length.out=178)
newMAP = rep(mean(dat$mcMAP), length(newforest.))
neweffort = rep(mean(dat$mceffort), length(newforest.))
newMAT = rep(mean(dat$mcMAT), length(newforest.))
newaltitude = rep(mean(dat$mcaltitude), length(newforest.))
newmethod = dat$method

#Creating graph showing forest and MAP effects on Eulaema_nigrita
y_hat = predict(m, newdata=list(mcMAP=newMAP,
                                mceffort=neweffort,
                                forest.=newforest.,
                                method=newmethod,
                                mcMAT=newMAT,
                                mcaltitude=newaltitude), 
                type="response")

newMAP2 = rep(mean(dat$mcMAP)+sd(dat$mcMAP), length(newforest.))
y_hat2 = predict(m, newdata=list(mcMAP=newMAP2,
                                mceffort=neweffort,
                                forest.=newforest.,
                                method=newmethod,
                                mcMAT=newMAT,
                                mcaltitude=newaltitude), 
                type="response")

newMAP3 = rep(mean(dat$mcMAP)-sd(dat$mcMAP), length(newforest.))
y_hat3 = predict(m, newdata=list(mcMAP=newMAP3,
                                 mceffort=neweffort,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT,
                                 mcaltitude=newaltitude), 
                 type="response")


ggplot(MAP, data =dat, mapping = aes(x=forest., y=Eulaema_nigrita)) +
  geom_point() +
  geom_smooth(method=glm, aes(newforest., y_hat, colour = "MAP=mean")) +
  geom_smooth(method=glm, aes(newforest., y_hat2, colour = "MAP=mean+SD")) +
  geom_smooth(method=glm, aes(newforest., y_hat3, colour = "MAP=mean-SD")) +
  labs(colour='MAP effects')+
  geom_hline(yintercept=99.98051, linetype = "dashed")+
  geom_hline(yintercept=29.52271, linetype = "dashed")+
  xlab("Forest cover")+
  ylab(expression(paste(italic("E.nigrita"),"abundance")))
ggsave("MAP.png")

#Creating graph showing Forest and MAT effects on Eulaema_nigrita
newMAT2 = rep(mean(dat$mcMAT)+sd(dat$mcMAT), length(newforest.))
y_hat4 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT2,
                                 mcaltitude=newaltitude), 
                 type="response")

newMAT3 = rep(mean(dat$mcMAT)-sd(dat$mcMAT), length(newforest.))
y_hat5 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT3,
                                 mcaltitude=newaltitude), 
                 type="response")


ggplot(MAT, data =dat, mapping = aes(x=forest., y=Eulaema_nigrita)) +
  geom_point() +
  geom_smooth(method=glm, aes(newforest., y_hat, colour = "MAT=mean")) +
  geom_smooth(method=glm, aes(newforest., y_hat4, colour = "MAT=mean+SD")) +
  geom_smooth(method=glm, aes(newforest., y_hat5, colour = "MAT=mean-SD")) +
  labs(colour='MAT effects')+
  geom_hline(yintercept=99.98051, linetype = "dashed")+
  geom_hline(yintercept=29.52271, linetype = "dashed")+
  xlab("Forest cover")+
  ylab(expression(paste(italic("E.nigrita"),"abundance")))
ggsave("MAT.png")

#Creating graph showing Forest and effort effects on Eulaema_nigrita
neweffort2 = rep(mean(dat$mceffort)+sd(dat$mceffort), length(newforest.))
y_hat6 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort2,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT,
                                 mcaltitude=newaltitude), 
                 type="response")

neweffort3 = rep(mean(dat$mceffort)-sd(dat$mceffort), length(newforest.))
y_hat7 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort3,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT,
                                 mcaltitude=newaltitude), 
                 type="response")


ggplot(Effort, data =dat, mapping = aes(x=forest., y=Eulaema_nigrita)) +
  geom_point() +
  geom_smooth(method=glm, aes(newforest., y_hat, colour = "Effort=mean")) +
  geom_smooth(method=glm, aes(newforest., y_hat6, colour = "Effort=mean+SD")) +
  geom_smooth(method=glm, aes(newforest., y_hat7, colour = "Effort=mean-SD")) +
  labs(colour='Effort effects')+
  geom_hline(yintercept=99.98051, linetype = "dashed")+
  geom_hline(yintercept=29.52271, linetype = "dashed")+
  xlab("Forest cover")+
  ylab(expression(paste(italic("E.nigrita"),"abundance")))
ggsave("Effort.png")

#Creating graph showing Forest and altitude effects on Eulaema_nigrita
newaltitude2 = rep(mean(dat$mcaltitude)+sd(dat$mcaltitude), length(newforest.))
y_hat8 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT,
                                 mcaltitude=newaltitude2), 
                 type="response")

newaltitude3 = rep(mean(dat$mcaltitude)-sd(dat$mcaltitude), length(newforest.))
y_hat9 = predict(m, newdata=list(mcMAP=newMAP,
                                 mceffort=neweffort,
                                 forest.=newforest.,
                                 method=newmethod,
                                 mcMAT=newMAT,
                                 mcaltitude=newaltitude3), 
                 type="response")


ggplot(Altitude, data =dat, mapping = aes(x=forest., y=Eulaema_nigrita)) +
  geom_point() +
  geom_smooth(method=glm, aes(newforest., y_hat, colour = "Altitude=mean")) +
  geom_smooth(method=glm, aes(newforest., y_hat8, colour = "Altitude=mean+SD")) +
  geom_smooth(method=glm, aes(newforest., y_hat9, colour = "Altitude=mean-SD")) +
  labs(colour='Altitude effects')+
  geom_hline(yintercept=99.98051, linetype = "dashed")+
  geom_hline(yintercept=29.52271, linetype = "dashed")+
  xlab("Forest cover")+
  ylab(expression(paste(italic("E.nigrita"),"abundance")))
ggsave("Altitude.png")

#Graph of boxplot over methods used
ggplot(Method, data=dat, mapping = aes(method, Eulaema_nigrita))+
  geom_boxplot(aes(fill=method))+
  ylab(expression(paste(italic("E.nigrita"),"abundance")))
ggsave("method.png")
