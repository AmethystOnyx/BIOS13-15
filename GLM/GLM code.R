logit = function(x) log(x/(1-x))
invlogit = function(x) 1/(1+exp(-x))

x = rnorm(200, 10, 3)
eta =-2 + 0.4*x + rnorm(200, 0, 2)
p = invlogit(eta)
y = rbinom(200, 1, p)

m=glm(y~x,family=binomial(link="logit"))

coefs=summary(m)$coef
x_pred=seq(from=min(x),to=max(x),by=0.01)
y_hat=coefs[1,1]+coefs[2,1]*x_pred
p_hat=invlogit(y_hat)

plot(x, y, las=1)
lines(x_pred, p_hat)
abline(h=0.5, lty=2)
abline(v=-coefs[1,1]/coefs[2,1], lty=2)

install.packages("MuMIn")
library(MuMIn)

r.squaredGLMM(m)
mean(p_hat[which(y==1)])- mean(p_hat[which(y==0)])

dat = read.csv("dormancy.csv")
names(dat)

subdat = dat[dat$pop=="CC",]
mod3 = glm(germ2 ~ timetosowing + MCseed, "binomial", weights=nseed, data=subdat)
summary(mod3)
plot(subdat$timetosowing, subdat$germ2, 
     xlab="Duration of after-ripening (days)",
     ylab="Germination rate", las=1)
xvals = seq(min(subdat$timetosowing, na.rm=T),
            max(subdat$timetosowing, na.rm=T), 0.01)

coefs = summary(mod3)$coef
y_hat = coefs[1,1] + coefs[2,1]*xvals 
lines(xvals, invlogit(y_hat))

y_hat2 = coefs[1,1] + coefs[2,1]*xvals + coefs[3,1]*sd(subdat$MCseed)
lines(xvals, invlogit(y_hat2), lty=2)

y_hat3 = coefs[1,1] + coefs[2,1]*xvals - coefs[3,1]*sd(subdat$MCseed)
lines(xvals, invlogit(y_hat3), lty=2)

-coefs[1,1]/coefs[2,1]

x = rpois(200, 3)
hist(x, las=1)

x = seq(0, 20, 1)
y = dpois(x, lambda=1)
plot(x,y, type="b", las=1, xlab="k", ylab="P(x=k)", pch=16, col=1)
points(x, dpois(x, lambda=3), type="b", pch=16, col=2)
points(x, dpois(x, lambda=10), type="b", pch=16, col=3)
legend("topright", col=1:3, pch=16, 
       legend=c(expression(paste(lambda, " = 1")),
                expression(paste(lambda, " = 3")),
                expression(paste(lambda, " = 10"))))
