library(tidyverse)
library(glue)

# Simulation function
# Given starting and treatment distribution parameters, return vectors of simulated initial, final, and treatment data
simulate_observations <- function(n, t0_mean, t0_sd, treatment_effect_mean, treatment_effect_sd) {
  t0 <- rnorm(n=n, mean=t0_mean, sd=t0_sd)
  treatment <- rnorm(n=n, mean=treatment_effect_mean, sd=treatment_effect_sd)
  t1 <- t0 + treatment
  return(list(t0=t0, t1=t1, treatment=treatment))
}

# Parameters
n <- 10
t0_mean <- 10
t0_sd <- 2
treatment_effect_mean <- 1
treatment_effect_sd <- 1
reps <- 1000

# Simulate `reps` number of times
prog <- txtProgressBar(max=reps, style=3)
df <- 1:reps %>%
  map_dfr(function(i) {
    sim <- simulate_observations(n=n, t0_mean=t0_mean, t0_sd=t0_sd, treatment_effect_mean=treatment_effect_mean, treatment_effect_sd=treatment_effect_sd)
    t0 <- sim$t0
    t1 <- sim$t1
    res_paired <- t.test(t1, t0, paired=TRUE)
    res_unpaired <- t.test(t1, t0, paired=FALSE)
    setTxtProgressBar(prog, i)
    tibble(i=i, 
           paired=c(T,F), 
           n=n, 
           estimate=c(res_paired$estimate, res_unpaired$estimate[1] - res_unpaired$estimate[2]),
           t=c(res_paired$statistic, res_unpaired$statistic), 
           p=c(res_paired$p.value, res_unpaired$p.value), 
           sig=c(res_paired$p.value <= 0.05, res_unpaired$p.value <= 0.05), 
           t0_mean=t0_mean, 
           t0_sd=t0_sd, 
           eff_mean=treatment_effect_mean, 
           eff_sd=treatment_effect_sd)
  })
close(prog)

# Distribution of TP and FP as a function of pairing
df %>%
  ggplot(aes(x=paired, y=t)) +
  geom_point(aes(color=sig), position = position_jitter(width=0.2, height = 0)) +
  theme_bw()

# Power calculations
df %>%
  group_by(paired) %>%
  summarize(power=sum(sig)/n()) %>%
  ungroup()

######################################
# Code to create figures in slides
######################################

# Simulate data
sim <- simulate_observations(n=n, t0_mean=t0_mean, t0_sd=t0_sd, treatment_effect_mean=treatment_effect_mean, treatment_effect_sd=treatment_effect_sd) %>%
  as_tibble() %>%
  mutate(subject=1:n())

# Paired and unpaired t-testst
t.test(sim$t1, sim$t0, paired = F)
t.test(sim$t1, sim$t0, paired = T)

# Plot: initial sample distribution
png("sim1.png", width=1000, height = 1000, res=300)
sim %>%
  select(-treatment) %>%
  gather(timepoint, value, t0, t1) %>%
  mutate(timepoint=case_when(timepoint=="t0" ~ "Baseline",
                             timepoint=="t1" ~ "Treated")) %>%
  ggplot(aes(x=timepoint, y=value)) +
  #geom_path(aes(group=subject), arrow=arrow(angle=20)) +
  geom_point(aes(color=timepoint), size=5) +
  scale_color_manual(values=c("black", "transparent"), guide="none") +
  xlab("Timepoint") +
  ylab("Measure") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))
dev.off()

# Treatment effect
png("sim2.png", width=1000, height = 1000, res=300)
sim %>%
  select(-treatment) %>%
  gather(timepoint, value, t0, t1) %>%
  mutate(timepoint=case_when(timepoint=="t0" ~ "Baseline",
                             timepoint=="t1" ~ "Treated")) %>%
  ggplot(aes(x=timepoint, y=value)) +
  geom_path(aes(group=subject), arrow=arrow(angle=20)) +
  geom_point(aes(color=timepoint), size=5) +
  scale_color_manual(values=c("black", "transparent"), guide="none") +
  xlab("Timepoint") +
  ylab("Measure") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))
dev.off()

# Final data
png("sim3_unpaired.png", width=1000, height = 1000, res=300)
sim %>%
  select(-treatment) %>%
  gather(timepoint, value, t0, t1) %>%
  mutate(timepoint=case_when(timepoint=="t0" ~ "Baseline",
                             timepoint=="t1" ~ "Treated")) %>%
  ggplot(aes(x=timepoint, y=value)) +
  geom_point(aes(color=timepoint), size=5) +
  scale_color_manual(values=c("black", "black"), guide="none") +
  xlab("Timepoint") +
  ylab("Measure") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))
dev.off()

# Final data, grouped
png("sim3_paired.png", width=1000, height = 1000, res=300)
sim %>%
  select(-treatment) %>%
  gather(timepoint, value, t0, t1) %>%
  mutate(timepoint=case_when(timepoint=="t0" ~ "Baseline",
                             timepoint=="t1" ~ "Treated")) %>%
  ggplot(aes(x=timepoint, y=value)) +
  geom_path(aes(group=subject)) +
  geom_point(aes(color=timepoint), size=5) +
  scale_color_manual(values=c("black", "black"), guide="none") +
  xlab("Timepoint") +
  ylab("Measure") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))
dev.off()

# Single plot
t0 <- sim$t0
t1 <- sim$t1
res_paired <- t.test(t1, t0, paired=TRUE)
res_unpaired <- t.test(t1, t0, paired=FALSE)

dfp <- tibble(i=0, 
       paired=c(T,F), 
       n=n, 
       estimate=c(res_paired$estimate, res_unpaired$estimate[1] - res_unpaired$estimate[2]),
       t=c(res_paired$statistic, res_unpaired$statistic), 
       p=c(res_paired$p.value, res_unpaired$p.value), 
       sig=c(res_paired$p.value <= 0.05, res_unpaired$p.value <= 0.05), 
       t0_mean=t0_mean, 
       t0_sd=t0_sd, 
       eff_mean=treatment_effect_mean, 
       eff_sd=treatment_effect_sd)

png("power_single.png", width=1000, height = 1000, res=300)
dfp %>%
  ggplot(aes(x=paired, y=t)) +
  geom_point(aes(color=sig), size=3) +
  ylim(0, 13) +
  xlab("Paired?") +
  ylab("t-statistic") +
  scale_color_discrete(name="Significant?") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))
dev.off()

# Many plots
pos <- position_jitter(width=0.2, height = 0)
png("power_1000.png", width=1000, height = 1000, res=300)
dfp %>%
  ggplot(aes(x=paired, y=t)) +
  geom_point(aes(color=sig), size=3) +
  geom_point(aes(color=sig), data=df, position=pos) +
  ylim(0, 13) +
  xlab("Paired?") +
  ylab("t-statistic") +
  scale_color_discrete(name="Significant?") +
  theme_bw() +
  theme(axis.title = element_text(size=16),
        axis.text=element_text(size=12))  
dev.off()

# Power
df %>%
  group_by(paired) %>%
  summarize(power=sum(sig)/n()) %>%
  ungroup()

save.image("paired_power.RData")
