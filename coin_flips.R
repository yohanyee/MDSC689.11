library(tidyverse)
library(glue)

# How many heads is significant for size=10 when using a fair coin?
qbinom(p=0.025, size=10, prob = 0.5, lower.tail = F)

# Distirbution of expected false positives in an 8x8 grid when repeating the above experiment
probs <- replicate(
  100000, {
    out <- rbinom(n=64, size=10, prob = 0.5)
    length(which(out >= 8))
  }
) %>% table %>% `/`(100000)

# Plot the above distribution
df_probs <- tibble(heads=names(probs), prob=as.numeric(probs)) %>%
  mutate(heads=factor(heads, levels=names(probs)))
df_probs %>%
  ggplot(aes(x=heads, y=prob)) +
  geom_bar(stat='identity') +
  xlab("Number of significant voxels [heads > threshold]") +
  ylab("Probability") +
  theme_bw()

# Null distribution for 10 fair coin flips
hist(rbinom(n=100000, size=10, prob = 0.5))
probs <- rbinom(n=100000, size=10, prob = 0.5) %>% table %>% `/`(100000)
df_probs <- tibble(heads=names(probs), prob=as.numeric(probs)) %>%
  mutate(heads=factor(heads, levels=names(probs)))
df_probs %>%
  ggplot(aes(x=heads, y=prob)) +
  geom_bar(stat='identity') +
  xlab("Number of heads [single experiment of 10 flips]") +
  ylab("Probability") +
  theme_bw()
