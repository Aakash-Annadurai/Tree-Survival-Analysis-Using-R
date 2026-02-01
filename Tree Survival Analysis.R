library(survival)

df <- read.csv("Tree_Data.csv")
s <- Surv(df$Time, df$Event)

# 1) Kaplan–Meier (KM)
fit_species <- survfit(s ~ Species, data = df)

# Plot
plot(fit_species, col = 1:length(unique(df$Species)),
     xlab = "Time", ylab = "Survival Probability")
legend("bottomleft", legend = levels(as.factor(df$Species)),
       col = 1:length(unique(df$Species)), lty = 1)

cox <- coxph(Surv(Time, Event) ~ Species, data=df)
summary(cox)

