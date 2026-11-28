library(tidyverse)
library(multcomp)
library(ggeffects)

sphinx<-read.csv("Glacial_succession_survey/data/Ortho_SamplingPoints_Sphinx.csv")
sphinx<-mutate(sphinx, Landcover_class=ifelse(Landcover_class=="Water", "Ground", Landcover_class))
sent<-read.csv("Glacial_succession_survey/data/Ortho_SamplingPoints_Sentinel.csv")
sent<-mutate(sent, Landcover_class=ifelse(Landcover_class=="Water", "Ground", Landcover_class))

unique(sphinx$Landcover_class)
unique(sent$Landcover_class)

sphinx$Time_period = factor(sphinx$Time_period, levels = c("Pre_1928", "1928_49", "1949_77"))
sent$Time_period = factor(sent$Time_period, levels = c("Pre_1928", "1928_49", "1949_69", "1969_77"))

unique(sphinx$Time_period)
unique(sent$Time_period)

sphinx$Landcover_class=factor(sphinx$Landcover_class, levels= c("Ground", "Vegetation"))
sent$Landcover_class=factor(sent$Landcover_class, levels= c("Ground", "Vegetation"))

mod_sphinx <- glm(
  Landcover_class ~ Time_period ,
  data = sphinx,
  family = binomial)
summary(mod_sphinx)
tukey_sphinx<-glht(mod_sphinx, linfct = mcp(Time_period = "Tukey"))
summary(tukey_sphinx)

mod_sent <- glm(
  Landcover_class ~ Time_period ,
  data = sent,
  family = binomial)

summary(mod_sent)
tukey_sent<-glht(mod_sent, linfct = mcp(Time_period = "Tukey"))
summary(tukey_sent)

pred_sphinx <- ggpredict(mod_sphinx, terms = c("Time_period"))
pred_sent <- ggpredict(mod_sent, terms = c("Time_period"))


a<-ggplot(pred_sphinx, aes(x = x, y = predicted)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high))+
#  scale_y_continuous(breaks = seq(floor(min(pred_conf$predicted) / 0.1) * 0.1, ceiling(max(pred_conf$predicted) / 0.1 * 0.1), by = 0.1)) +
  labs(
    x = " ",
    y = "Pred probability of vegetation",
    #colour = "Time",
    #fill = "Time",
    title = "Sphinx") +
   theme_bw()
b<-ggplot(pred_sent, aes(x = x, y = predicted)) +
   geom_pointrange(aes(ymin = conf.low, ymax = conf.high))+
  #  scale_y_continuous(breaks = seq(floor(min(pred_conf$predicted) / 0.1) * 0.1, ceiling(max(pred_conf$predicted) / 0.1 * 0.1), by = 0.1)) +
  labs(
    x = "Time period",
    y = "Pred probability of vegetation",
    #colour = "Time",
    #fill = "Time",
    title = "Sentinel") +
  theme_bw()

gridExtra::grid.arrange(a,b)
