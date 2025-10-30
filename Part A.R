rm(list=ls())
library(readxl)
library(survival)

df = read_excel('../STD_2025_hildebrand.xlsx')
head(df, 3)
str(df)

attach(df)



# Question 1
## Survival Curves of three types of initial infections

km = survfit(Surv(time, cens)~type, type="kaplan-meier")

plot(km, lty=c(1,2,3), col=c("black","blue","red"), xlab="Time to reinfection (days)", ylab="Estimated survival function",
     main="Estimated Survival Functions of \n three different types of initial infections")
legend("bottomleft", lty=c(1,2,3), col=c("black","blue","red"), legend=c("Gonorrhea","Chlamydia","Both"))



# Question 2
## Estimating quartiles of survival curves for the three groups

get_quartile_ci = function(fit, p = 0.5) {
  surv = fit$surv
  surv_std_err = fit$std.err
  times = fit$time
  
  est_idx = which(surv <= (1 - p))
  
  if (length(est_idx) == 0) {
    return(data.frame(
      Estimate = NA,
      Lower_CI = NA,
      Upper_CI = NA
    ))
  }
  
  Estimate = min(times[est_idx])
  ci_idx = which(abs((surv - (1 - p)) / surv_std_err) <= 1.96)
  
  if (length(ci_idx) == 0) {
    Lower_CI = NA
    Upper_CI = NA
  } else {
    Lower_CI = min(times[ci_idx])
    Upper_CI = max(times[ci_idx])
  }
  
  return(data.frame(
    Estimate = Estimate,
    Lower_CI = Lower_CI,
    Upper_CI = Upper_CI
  ))
}


surv_group1 = survfit(Surv(time, cens)~1, subset=(type==1), type="kaplan-meier")
surv_group2 = survfit(Surv(time, cens)~1, subset=(type==2), type="kaplan-meier")
surv_group3 = survfit(Surv(time, cens)~1, subset=(type==3), type="kaplan-meier")

s1 = summary(surv_group1)
s2 = summary(surv_group2)
s3 = summary(surv_group3)

### First Quartile : p=0.25
print("Gonorrhea first quartile: ")
print(get_quartile_ci(s1, p=0.25))

print("Chlamydia first quartile: ")
get_quartile_ci(s2, p=0.25)

print("Both types first quartile: ")
get_quartile_ci(s3, p=0.25)

### Median: p=0.5
print("Gonorrhea median: ")
print(get_quartile_ci(s1, p=0.5))

print("Chlamydia median: ")
get_quartile_ci(s2, p=0.5)

print("Both types median: ")
get_quartile_ci(s3, p=0.5)

s1$table
s2$table
s3$table

### Third Quartile: p=0.75
print("Gonorrhea third quartile: ")
print(get_quartile_ci(s1, p=0.75))

print("Chlamydia third quartile: ")
get_quartile_ci(s2, p=0.75)

print("Both types third quartile: ")
get_quartile_ci(s3, p=0.75)




# Question 3 
## Hypothesis test to check for differences between survival times of the three groups

### Used Gehan's test since there are a large amount of time points, thus adding more weight to time points with many data makes sense
sd = survdiff(Surv(time, cens)~type, rho=0)
sd

test_stat = sd$chisq
p_val = pchisq(test_stat, df=2, lower.tail = F)
p_val

## Pair-wise tests
### Group 1 vs Group 2
g12 = df[(df$type == 1) | (df$type == 2),]
sd12 = survdiff(Surv(g12$time, g12$cens)~g12$type)
sd12
sd12$chisq
p_val12 = pchisq(sd12$chisq, df=1, lower.tail = F)
p_val12

### Group 1 vs Group 3
g13 = df[(df$type == 1) | (df$type == 3),]
sd13 = survdiff(Surv(g13$time, g13$cens)~g13$type)
sd13
sd13$chisq
p_val13 = pchisq(sd13$chisq, df=1, lower.tail = F)
p_val13

### Group 2 vs Group 3
g23 = df[(df$type == 2) | (df$type == 3),]
sd23 = survdiff(Surv(g23$time, g23$cens)~g23$type)
sd23
sd23$chisq
p_val23 = pchisq(sd23$chisq, df=1, lower.tail = F)
p_val23


# Question 4
## Trend Test: From the plot, it seems S_both >= S_chlamydia >= S_gonorrhea
## Thus H0: h_both <= h_chlamydia <= h_gonorrhea ===> h3 <= h2 <= 1
Z = c(-4.759, -5.594, 10.353)
a = c(1,2,3)

df["rank_order"] = 4-type
sd = survdiff(Surv(time, cens)~rank_order, data=df, rho=0)

var = sd$var
var

denom = 0
for (i in 1:length(a)){
  for (j in 1:length(a)){
    ai = a[i]
    aj = a[j]
    var_ij = var[i,j]
    denom = denom + ai*aj*var_ij
  }
}
denom = sqrt(denom)

test_stat = sum(a*Z)/denom          # ~N(0,1)

test_stat
p_val = pnorm(test_stat, lower.tail = F)
print(p_val)



# Question 5

### Modifying the data: adding dummy variables for the groups
df["Z_chlamydia"] <- ifelse(df$type == 2, 1, 0)
df["Z_both"] <- ifelse(df$type == 3, 1, 0)
#write.csv(df, file="../modified_data.csv", row.names = F)

attach(df)

## (b) Check if the type of infection is dependent on time

### METHOD 1
g1 = summary(survfit(Surv(time, cens)~1, subset = (type==1), conf.type="none"))
g2 = summary(survfit(Surv(time, cens)~1, subset = (type==2), conf.type="none"))
g3 = summary(survfit(Surv(time, cens)~1, subset = (type==3), conf.type="none"))

nelaalg1 = cumsum(g1$n.event/g1$n.risk)
nelaalg2 = cumsum(g2$n.event/g2$n.risk)
nelaalg3 = cumsum(g3$n.event/g3$n.risk)

logg1 = log(nelaalg1)
logg2 = log(nelaalg2)
logg3 = log(nelaalg3)

plot(sort(g1$time), sort(logg1), type = "s",main="Check for \n proportional hazards assumption", 
     xlab="Time to reinfection (days)", ylab = "Log cumulative hazard rates", lty=1, col="black")
lines(sort(g2$time), sort(logg2), type="s", lty=2, col="red")
lines(sort(g2$time), sort(logg2), type="s", lty=3, col="blue")
legend("bottomright", legend = c('Gonorrhea','Chlamydia','Both types'), lty=c(1,2,3), col=c("black","red","blue"))

### METHOD 2
all.times = sort(unique(c(g1$time, g2$time, g3$time)))
log.H = matrix(0, nrow=length(all.times), ncol=3)
res = cbind(all.times, log.H)
dimnames(res) = list(c(), c("all times","logH.g1","logH.g2","logH.g3"))
res[match(g1$time, all.times), "logH.g1"] = logg1
res[match(g2$time, all.times), "logH.g2"] = logg2
res[match(g3$time, all.times), "logH.g3"] = logg3

for (i in 1:length(all.times)){
  if (res[i, "logH.g1"]==0){
    res[i, "logH.g1"] = res[(i-1),"logH.g1"]
  }
}
for (i in 1:length(all.times)){
  if (res[i, "logH.g2"]==0){
    res[i, "logH.g2"] = res[(i-1),"logH.g2"]
  }
}
for (i in 1:length(all.times)){
  if (res[i, "logH.g3"]==0){
    res[i, "logH.g3"] = res[(i-1),"logH.g3"]
  }
}

plot(x=all.times, y=(res[,"logH.g2"]-res[,"logH.g1"]), type="s",
     main="Check for \n proportional hazards assumption", 
     xlab="times to re-infection (days)", ylab = "difference in log cumulative hazard rates", lty=3, col="black")
lines(x=all.times, y=(res[,"logH.g3"]-res[,"logH.g1"]), type="s", lty=2, col="blue")
legend("bottomright", col=c("black","blue"), lty=c(3,2), legend=c("logH2-logH1","logH3-logH1"))

### METHOD 3
all.times = sort(unique(c(g1$time, g2$time, g3$time)))

H.matrix = matrix(0, nrow = length(all.times), ncol = 4)
colnames(H.matrix) = c("time", "group1", "group2", "group3")
H.matrix[, "time"] = all.times

get_step_values <- function(all_times, times, hazards) {
  vals <- numeric(length(all_times))
  current <- 0
  
  for (i in seq_along(all_times)) {
    t <- all_times[i]
    idx <- max(which(times <= t), na.rm = TRUE)
    
    if (length(idx) == 0 || is.infinite(idx)) {
      vals[i] <- 0   
    } else {
      vals[i] <- hazards[idx]
    }
  }
  
  return(vals)
}

H.matrix[, "group1"] <- get_step_values(all.times, g1$time, nelaalg1)
H.matrix[, "group2"] <- get_step_values(all.times, g2$time, nelaalg2)
H.matrix[, "group3"] <- get_step_values(all.times, g3$time, nelaalg3)


plot(H.matrix[,"group1"], H.matrix[,"group2"], type="s", main="Check for \n proportional hazards assumption",
     xlab="Gonorrhea group cumulative hazard", ylab="Other group cumulative hazard")
lines(H.matrix[,"group1"], H.matrix[,"group3"], type="s", lty=2, col="blue")
legend("bottomright", col=c("black","blue"), lty=c(1,2), legend=c("Chlamydia","Both"))
abline(0, 1, lty=4, col="red")

