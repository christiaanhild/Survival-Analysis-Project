rm(list=ls())
library(readxl)
library(survival)

df = read.csv('../modified_data.csv')

head(df, 3)
str(df)

attach(df)


# Question 1
theta = 0.8395
theta_se = 0.2657

sigma = 1.2694
sigma_se = 0.0741

## theta=1
test_stat = (theta-1)^2/(theta_se)^2
test_stat

p_val = pchisq(test_stat, df=1, lower.tail = F)
p_val

## sigma=1
test_stat = (sigma-1)^2/(sigma_se)^2
test_stat

p_val = pchisq(test_stat, df=1, lower.tail = F)
p_val

## theta=0
test_stat = (theta-0)^2/(theta_se)^2
test_stat

p_val = pchisq(test_stat, df=1, lower.tail = F)
p_val


# Question 4
mu = 6.411
gamma_chlamydia = 0.503
gamma_both = 0.494
gamma_condom = 0.376
sigma = 1.269

lambda = exp(-mu/sigma)
alpha = 1/sigma

beta_chlamydia = -gamma_chlamydia/sigma
beta_both = -gamma_both/sigma
beta_condom = -gamma_condom/sigma

## Cox-Snell residual plot
CS.residuals = lambda * time^alpha * exp(beta_chlamydia*Z_chlamydia + beta_both*Z_both + beta_condom*Z_condom)

aa = survfit(Surv(CS.residuals, cens)~1, conf.type="none")

plot(aa, fun="cumhaz", conf.int=F, main="Cox-Snell residual plot", xlab="residuals", ylab="estimated cumulative H(t)")
abline(0,1,lty=4, col="red")


## Deviance Residuals -> for outliers
model = survreg(Surv(time, cens)~Z_chlamydia+Z_both+Z_condom, dist="weibull")

dev.res = residuals(model, type="deviance")

plot(x=obs, y=dev.res, main="Check for outliers - deviance residuals", xlab="observation id", ylab="deviance residuals")
abline(h=1.96, col="red", lty=4)
abline(h=-1.96, col="red", lty=4)

## Influential Observations
score.res = residuals(model, type="dfbetas")

#### Z_chlamydia
plot(x=obs, y=score.res[,"Z_chlamydia"], main="Plot for influential observations\n Score residuals for chlamydia variable",
     xlab="observation id", ylab="score residuals for Z_chlamydia")
abline(h=0,col="red", lty=4)

#### Z_both
plot(x=obs, y=score.res[,"Z_both"], main="Plot for influential observations\n Score residuals for both variable",
     xlab="observation id", ylab="score residuals for Z_both")
abline(h=0,col="red", lty=4)

#### Z_condom
plot(x=obs, y=score.res[,"Z_condom"], main="Plot for influential observations\n Score residuals for condom variable",
     xlab="observation id", ylab="score residuals for Z_condom")
abline(h=0,col="red", lty=4)

