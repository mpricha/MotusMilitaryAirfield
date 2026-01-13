
library(tidyverse)
library(ggplot2)
library(ggtext)
library(ggsci)

library(nlraa)
library(minpack.lm)


dist_to_runway <- read.csv("dist_to_runway.csv") %>% 
  select(-c(X))
gfafb_summaryData <- read.csv("gfafb_summaryData.csv") %>% 
  select(-c(X))


df <- inner_join(dist_to_runway,gfafb_summaryData)
nrow(df)

source("distance_functions.R")


plyr::ddply(df, ~ Species, function(x){mean(x$value)})
plyr::ddply(df, ~ Species, function(x){sd(x$value)})
t.test(log(value+1) ~ Species, data = df, alternative = "two.sided")


#by species for nodes
plyr::ddply(df, ~ Species, function(x){mean(x$node_days_detected, na.rm = T)})
t.test(log(node_days_detected) ~ Species, data = df, alternative = "two.sided")

plyr::ddply(df, ~ Species, function(x){min(x$node_min_date, na.rm = T)})

plyr::ddply(df, ~ Species, function(x){max(x$node_max_date, na.rm = T)})

plyr::ddply(df, ~ Species, function(x){mean(x$node_mean_runlen, na.rm = T)})
t.test(log(node_mean_runlen) ~ Species, data = df, alternative = "two.sided")

plyr::ddply(df, ~ Species, function(x){max(x$node_max_runlen, na.rm = T)})
t.test(log(node_max_runlen) ~ Species, data = df, alternative = "two.sided")

#by species for towers
plyr::ddply(df, ~ Species, function(x){mean(x$tower_days_detected, na.rm = T)})
t.test(log(tower_days_detected) ~ Species, data = df, alternative = "two.sided")

plyr::ddply(df, ~ Species, function(x){min(x$tower_min_date, na.rm = T)})

plyr::ddply(df, ~ Species, function(x){max(x$tower_max_date, na.rm = T)})

plyr::ddply(df, ~ Species, function(x){mean(x$tower_mean_runlen, na.rm = T)})
t.test(log(tower_mean_runlen) ~ Species, data = df, alternative = "two.sided")

plyr::ddply(df, ~ Species, function(x){max(x$tower_max_runlen, na.rm = T)})
t.test(log(tower_max_runlen) ~ Species, data = df, alternative = "two.sided")



df2 <- df %>%
  select(node_days_detected,tower_days_detected) %>%
  pivot_longer(everything(),names_to = "network", values_to = "days_detected")
t.test(log(days_detected) ~ network, data = df2, alternative = "two.sided")
plyr::ddply(df2, ~ network, function(x){mean(x$days_detected, na.rm = T)})
plyr::ddply(df2, ~ network, function(x){sd(x$days_detected, na.rm = T)})

df2 <- df %>%
  select(node_max_runlen,tower_max_runlen) %>%
  pivot_longer(everything(),names_to = "network", values_to = "max_runlen")
t.test(log(max_runlen) ~ network, data = df2, alternative = "two.sided")
plyr::ddply(df2, ~ network, function(x){mean(x$max_runlen, na.rm = T)})
plyr::ddply(df2, ~ network, function(x){sd(x$max_runlen, na.rm = T)})



df2 <- df %>% 
  select(Species,value,node_max_runlen,tower_max_runlen) %>%
  pivot_longer(!c(Species,value),names_to = "network", values_to = "max_runlen")

lm_interaction1 <- lm(log(max_runlen) ~ log(value+1) * Species * network, data = df2)
summary(lm_interaction1)
anova(lm_interaction1)

lm_interaction1 <- lm(log(node_max_runlen) ~ log(value+1) * Species, data = df)
summary(lm_interaction1)
anova(lm_interaction1)

lm_interaction1 <- lm(log(tower_max_runlen) ~ log(value+1) * Species, data = df)
summary(lm_interaction1)
anova(lm_interaction1)


###

df2 <- df %>%
  filter(!is.na(node_max_runlen))

cor.test(log(df2$value+1),log(df2$node_max_runlen))
text = "R = -0.533 \np < 0.001 \nn = 42"

FIG_runlen_nodes <- ggplot(data = df2, aes(y = log(node_max_runlen), x = log(value+1))) +
  geom_point(aes(fill = Species), shape = 21, size = 4) +
  geom_smooth(color = "black", method = lm, fill = NA, show.legend = F) +
  labs(y = "Run Length (log)", x ="Distance to airfield (m) (log)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.9, .85),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() + scale_color_rickandmorty() + 
  annotate("text", x=1.5, y = 4, label = text, size = 6)
FIG_runlen_nodes

ggsave("FIG_runlen_nodes.png", plot = FIG_runlen_nodes, width = 8, height = 6)


### 

df2 <- df %>%
  filter(!is.na(tower_max_runlen))

cor.test(log(df2$value + 1),log(df2$tower_max_runlen))
text = "R = -0.030 \np = 0.848 \nn = 44"

FIG_runlen_tower <- ggplot(data = df2, aes(y = log(tower_max_runlen), x = log(value+1))) +
  geom_point(aes( fill = Species), shape = 21, size = 4) +
  geom_smooth(color = "black", method = lm, fill = NA, show.legend = F) +
  labs(y = "Run Length (log)", x ="Distance to airfield (m) (log)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.15, .15),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() +  scale_color_rickandmorty() +
  annotate("text", x=1, y = 7.5, label = text, size = 6)
FIG_runlen_tower

ggsave("FIG_runlen_towers.png", plot = FIG_runlen_tower, width = 8, height = 6)

fisher_z(-0.533,42,-0.030,44)



df2 <- df %>% 
  select(Species,value,node_days_detected,tower_days_detected) %>%
  pivot_longer(!c(Species,value),names_to = "network", values_to = "days_detected")

lm_interaction1 <- lm(log(days_detected) ~ log(value+1) * Species * network, data = df2)
summary(lm_interaction1)
anova(lm_interaction1)

df2 <- df %>%
  filter(!is.na(node_days_detected))

cor.test(log(df2$value+1),log(df2$node_days_detected))
text = "R = -0.552 \np < 0.001 \nn = 42"

FIG_days_nodes <- ggplot(data = df2, aes(y = log(node_days_detected), x = log(value+1))) +
  geom_point(aes(fill = Species), shape = 21, size = 4) +
  geom_smooth(color = "black", method = lm, fill = NA, show.legend = F) +
  labs(y = "Days Detected (log)", x ="Distance to airfield (m) (log)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.9, .85),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() + scale_color_rickandmorty() + 
  annotate("text", x=1.5, y = 1, label = text, size = 6)
FIG_days_nodes

ggsave("FIG_days_nodes.png", plot = FIG_days_nodes, width = 8, height = 6)

df2 <- df %>%
  filter(!is.na(tower_days_detected))

cor.test(log(df2$value + 1),log(df2$tower_days_detected))
text = "R = -0.140 \np = 0.364 \nn = 44"

FIG_days_tower <- ggplot(data = df2, aes(y = log(tower_days_detected), x = log(value+1))) +
  geom_point(aes( fill = Species), shape = 21, size = 4) +
  geom_smooth(color = "black", method = lm, fill = NA, show.legend = F) +
  labs(y = "Days Detected (log)", x ="Distance to airfield (m) (log)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.15, .15),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() +  scale_color_rickandmorty() +
  annotate("text", x=1, y = 4, label = text, size = 6)
FIG_days_tower

ggsave("FIG_days_towers.png", plot = FIG_days_tower, width = 8, height = 6)

fisher_z(-0.552,42,-0.140,44)



##

hist(df$node_total_detect)
hist(df$node_days_detected)
hist(df$tower_total_detect)
hist(df$tower_days_detected)
hist(df$value)

df2 <- df %>% 
  select(Species,value,node_days_detected,tower_days_detected) %>%
  pivot_longer(!c(Species,value),names_to = "network", values_to = "days_detected")

lm_interaction1 <- lm(log(days_detected) ~ log(value+1) * Species * network, data = df2)
summary(lm_interaction1)
anova(lm_interaction1)

df2 <- df %>% filter(!is.na(node_days_detected))

exp.mod_n <- nls(formula = node_days_detected ~ SSasymp(value, b, a, S), data = df2)

a <- round(coef(exp.mod_n)[['a']], digits = 0)
S <- round(exp(coef(exp.mod_n)[["S"]]), digits = 5)
b <- round(coef(exp.mod_n)[['b']], digits = 0)

exp.mod_n2 <- nls(node_days_detected ~ a * exp(- S * value) + b, 
                  start = list(a = a, S = S, b = b), 
                  data = df2)

# Get model predictions
df2$pred_exp <- predict(exp.mod_n2)

summary(exp.mod_n2)

lm_start_n <- lm(node_days_detected ~ value, data = df2)
summary(lm_start_n)

df2$pred_lm <- predict(lm_start_n)

fit_node <- minpack.lm::nlsLM(formula = node_days_detected ~ lp(value, a, b, jp),
                              data = df2,
                              start = list(a = lm_start_n[["coefficients"]][["(Intercept)"]],
                                           b = lm_start_n[["coefficients"]][["value"]],
                                           jp = median(df2$value)),
                              trace = TRUE)

summary(fit_node)

df2$pred_fit <- predict(fit_node)

df2 %>%
  filter(value > 2053) %>%
  select(node_days_detected) -> y
mu <- mean(y$node_days_detected)
sd(y$node_days_detected)
t.test(log(y), mu = log(mu))

df2 %>%
  filter(value < 2053) %>%
  select(node_days_detected) -> x
t.test(log(x), alternative = "greater", mu = log(mu))
mean(x$node_days_detected)
sd(x$node_days_detected)

t.test(log(x),log(y))

FIG_detects_nodes_models <- ggplot(data = df2, aes(y = node_days_detected, x = value)) +
  geom_point(aes( fill = Species), shape = 21, size = 4) +
  geom_line(aes(y = pred_exp), color = "darkgreen", lwd = 1) +
  geom_line(aes(y = pred_lm), color = "blue", lwd = 1) +
  geom_line(aes(y = pred_fit), color = "orange", lwd = 1) +
  geom_vline(xintercept = coef(fit_node)[["jp"]], color = "orange", linetype = "dashed", lwd = 0.5) +
  labs(y = "Days of Detections", x ="Distance to airfield (m)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.9, .85),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() #+  annotate("text", x=1.5, y = 4, label = text, size = 6)
FIG_detects_nodes_models

AIC(exp.mod_n2, lm_start_n, fit_node)

ggsave("FIG_modelcomp_nodes.png", plot = FIG_detects_nodes_models, width = 8, height = 6)



###
df2 <- df %>% filter(!is.na(tower_days_detected))

exp.mod_t <- nls(formula = tower_days_detected ~ SSasymp(value, b, a, S), data = df2, control = nls.control(maxiter = 1000))

a <- round(coef(exp.mod_t)[['a']], digits = 0)
S <- round(exp(coef(exp.mod_t)[["S"]]), digits = 5)
b <- round(coef(exp.mod_t)[['b']], digits = 0)

exp.mod_t2 <- nls(tower_days_detected ~ a * exp(- S * value) + b, 
                  start = list(a = a, S = S, b = b), 
                  data = df2,
                  control = nls.control(maxiter = 1000))

# Get model predictions
df2$pred <- predict(exp.mod_t2)

summary(exp.mod_t2)

df2$pred_exp <- predict(exp.mod_t2)

lm_start_t <- lm(tower_days_detected ~ value, data = df2)
summary(lm_start_t)

df2$pred_lm <- predict(lm_start_t)

fit_tower <- minpack.lm::nlsLM(formula = tower_days_detected ~ lp(value, a, b, jp),
                               data = df2,
                               start = list(a = lm_start_t[["coefficients"]][["(Intercept)"]],
                                            b = lm_start_t[["coefficients"]][["value"]],
                                            jp = median(df2$value)),
                               trace = TRUE)

summary(fit_tower)

df2$pred_fit <- predict(fit_tower)

FIG_detects_tower_models <- ggplot(data = df2, aes(y = tower_days_detected, x = value)) +
  geom_point(aes( fill = Species), shape = 21, size = 4) +
  geom_line(aes(y = pred_exp), color = "darkgreen", lwd = 1) +
  geom_line(aes(y = pred_lm), color = "blue", lwd = 1) +
  geom_line(aes(y = pred_fit), color = "orange", lwd = 1) +
  geom_vline(xintercept = coef(fit_tower)[["jp"]], color = "orange", linetype = "dashed", lwd = 0.5) +
  labs(y = "Days of Detections", x ="Distance to airfield (m)" ) +
  theme(panel.background = element_rect(fill = "white",color = "grey", linetype = "solid"),
        axis.line = element_line(color = "black"),
        plot.background = element_rect(fill = "white"),
        axis.title.y = element_markdown(size = rel(1.5)),axis.title.x = element_markdown(size = rel(1.5)),
        legend.text = element_markdown(size = rel(1.2)), legend.title = element_markdown(size = rel(1.1)), legend.position = c(0.9, .85),
        axis.text = element_markdown(size = rel(1.2))
  ) + scale_fill_rickandmorty() #+  annotate("text", x=1.5, y = 4, label = text, size = 6)
FIG_detects_tower_models

AIC(exp.mod_t2, lm_start_t, fit_tower)

ggsave("FIG_modelcomp_towers.png", plot = FIG_detects_tower_models, width = 8, height = 6)


