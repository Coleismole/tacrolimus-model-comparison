#one-compartment model, 5mg twice daily

dose <- 5 # mg
cl <- 20 # apparent clearance CL/F, L/h
v <- 200 # apparent volume V/F, L
ka <- 1 # absorption rate, per hour
tau <- 12 # dosing interval, h

k <- cl/v # elimination rate, per hour

# Concentration (mg/L) at time t (h) after one oral dose given at time 0
conc_one_dose <- function(t, dose, cl, v, ka) {
  k <- cl / v
  conc <- dose * ka / (v * (ka - k)) * (exp(-k * t) - exp(-ka * t))
  conc[t < 0] <- 0
  conc
}




t <- seq(0, 24, by = 0.1)
c1 <- conc_one_dose(t, dose, cl, v, ka)
plot(t, c1 * 1000, type = "l", xlab = "Time (h)", ylab = "Concentration (ng/mL)")




t <- seq(0, 168, by = 0.1)          # one week, in hours
dose_times <- seq(0, 156, by = tau) # a dose every 12 h

conc <- rep(0, length(t))           # start with zeros
for (td in dose_times) {
  conc <- conc + conc_one_dose(t - td, dose, cl, v, ka)
}

plot(t, conc * 1000, type = "l", xlab = "Time (h)", ylab = "Concentration (ng/mL)")


last <- t >= 156 & t <= 168         # the final dosing interval
mean(conc[last]) * 1000             # average concentration, ng/mL
min(conc[last]) * 1000              # trough, ng/mL