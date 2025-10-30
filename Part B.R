rm(list=ls())
library(readxl)
library(survival)

df = read.csv('../modified_data.csv')

head(df, 3)
str(df)

attach(df)


# Question 1
km = survfit(Surv(time, cens)~condom, type="kaplan-meier")

plot(km, lty=c(1,2), col=c("black","blue"), xlab="Time to reinfection (days)", ylab="Estimated survival function",
     main="Estimated Survival Functions \n for condom use/no condom use")
legend("bottomleft", lty=c(1,2), col=c("black","blue"), legend=c("Not frequent","Always do"))

## Different risk groups:
### gonorrhea
km = survfit(Surv(time, cens)~condom, subset = (type==1), type="kaplan-meier")
plot(km, lty=c(1,2), col=c("black","blue"), xlab="Time to reinfection (days)", ylab="Estimated survival function",
     main="Estimated Survival Functions \n for condom use/no condom use \n of gonorrhea group")
legend("bottomleft", lty=c(1,2), col=c("black","blue"), legend=c("Not frequent","Always do"))

### chlamydia
km = survfit(Surv(time, cens)~condom, subset = (type==2), type="kaplan-meier")
plot(km, lty=c(1,2), col=c("black","blue"), xlab="Time to reinfection (days)", ylab="Estimated survival function",
     main="Estimated Survival Functions \n for condom use/no condom use \n of chlamydia group")
legend("bottomleft", lty=c(1,2), col=c("black","blue"), legend=c("Not frequent","Always do"))

### both
km = survfit(Surv(time, cens)~condom, subset = (type==3), type="kaplan-meier")
plot(km, lty=c(1,2), col=c("black","blue"), xlab="Time to reinfection (days)", ylab="Estimated survival function",
     main="Estimated Survival Functions \n for condom use/no condom use \n of both infections group")
legend("bottomleft", lty=c(1,2), col=c("black","blue"), legend=c("Not frequent","Always do"))




# Question 2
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



fits = list(
  gon_no   = survfit(Surv(time, cens) ~ 1, subset = (type==1 & condom==1), type="kaplan-meier"),
  gon_yes  = survfit(Surv(time, cens) ~ 1, subset = (type==1 & condom==2), type="kaplan-meier"),
  chl_no   = survfit(Surv(time, cens) ~ 1, subset = (type==2 & condom==1), type="kaplan-meier"),
  chl_yes  = survfit(Surv(time, cens) ~ 1, subset = (type==2 & condom==2), type="kaplan-meier"),
  both_no  = survfit(Surv(time, cens) ~ 1, subset = (type==3 & condom==1), type="kaplan-meier"),
  both_yes = survfit(Surv(time, cens) ~ 1, subset = (type==3 & condom==2), type="kaplan-meier")
)

# Compute summaries
summaries = lapply(fits, summary)

# Helper function to print quartiles for each subgroup
print_quartiles = function(sum_fit, label) {
  cat("\n", label, "\n")
  cat("Q1 (25%):\n"); print(get_quartile_ci(sum_fit, p=0.25))
  cat("Median (50%):\n"); print(get_quartile_ci(sum_fit, p=0.5))
  cat("Q3 (75%):\n"); print(get_quartile_ci(sum_fit, p=0.75))
}

# Print results by group
print_quartiles(summaries$gon_no,  "Gonorrhea – Not Frequent Condom Use")
print_quartiles(summaries$gon_yes, "Gonorrhea – Always Uses Condoms")

print_quartiles(summaries$chl_no,  "Chlamydia – Not Frequent Condom Use")
print_quartiles(summaries$chl_yes, "Chlamydia – Always Uses Condoms")

print_quartiles(summaries$both_no,  "Both Infections – Not Frequent Condom Use")
print_quartiles(summaries$both_yes, "Both Infections – Always Uses Condoms")


# Question 3
k = 3

Z1 = c(11.160, -3.064, -8.096)
Sigma1 = matrix(c(16.1174,-8.4287,-7.6887, 
                  -8.4287, 32.8947, 24.4660,
                  -7.6887,-24.4660,32.1547), nrow=3, ncol=3, byrow=T)

Z2 = c(-0.3986, -2.8167, 3.2154)
Sigma2 = matrix(c(8.4561, -4.4504, -4.0057,
                  -4.4504, 15.3518, -10.9014,
                  -4.0057, -10.9014, 14.9070), nrow=3, ncol=3, byrow=T)

Z_pooled = Z1+Z2
Sigma_pooled = Sigma1+Sigma2

test_stat = t(Z_pooled[1:(k-1)]) %*% solve(Sigma_pooled[1:(k-1),1:(k-1)]) %*% Z_pooled[1:(k-1)]         # ~Chi squared df=k-1
test_stat

p_val = pchisq(test_stat, df=k-1, lower.tail = F)
p_val


# Question 5
## Modifying Data
df["Z_condom"] = df$condom-1
df["Z_condom_chlamydia"] = df$Z_condom * df$Z_chlamydia
df["Z_condom_both"] = df$Z_condom * df$Z_both
#write.csv(df, "../modified_data.csv", row.names = F)

