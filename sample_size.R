setwd("/Users/chiaramarzi/Desktop/misc/2025_Dinu/Chronodiet Manuscript/chronodiet_analyses/")

# delta is the average difference in weight between T1 and T2
# sd is the individual standard deviation of the weight, taking into account a correlation = 0.98 between individual T0 and T1 weight measurements
sd_GM <- 9.6
r <- 0.98
sd2_delta <- sd_GM^2+sd_GM^2-2*r*sd_GM^2

power.t.test(
  delta = 1,
  sd = sqrt(sd2_delta),
  sig.level = 0.05,
  power = 0.80,
  type = "two.sample",
  alternative = "two.sided"
)


