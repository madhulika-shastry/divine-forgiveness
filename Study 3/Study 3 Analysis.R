library(psych)
library(plyr)
library(dplyr)
library(tidyverse)
library(skimr)
library(mediation)
library(lavaan)
library(interactions)
library(lm.beta)
library(lmerTest)
library(tidyr)
library(questionr)
library(nlme)
library(emmeans)
library(performance)
library(MuMIn)
library(sjPlot)
library(ggplot2)

####Sample####
d<-read_csv("24-10_DATA.csv")
#504

d$correct<-rowSums(data.frame(d$comp_1,d$comp_2,d$comp_3,d$comp_4,d$comp_5,d$comp_6,
                              d$comp_7,d$comp_8,d$comp_9,d$comp_10),
                   na.rm=T)
max(d$correct)
min(d$correct)
d<-d[d$correct>=8,]
#500

describeBy(d$Age,d$Gender)
#226 M, 273 F, 1 NB
d$Gender<-ifelse(d$Gender==2,NA,d$Gender)

psych::describe(d$Age)
#39.67, sd = 13.29

describeBy(d$Age,d$RelAffil)
#297 Christian, 130 Catholic, 57 Protestant, 16 Other Christian

d$LVOG<-rowMeans(LVOG<-data.frame(d$LVOG_1,d$LVOG_2,d$LVOG_3,d$LVOG_4,d$LVOG_5,d$LVOG_6,d$LVOG_7))
psych::alpha(LVOG)
#.94

d$PVOG<-rowMeans(PVOG<-data.frame(d$PVOG_8,d$PVOG_9,d$PVOG_10,d$PVOG_11,d$PVOG_12,d$PVOG_13,d$PVOG_14))
psych::alpha(PVOG)
#.90


library(data.table)
data<-melt(setDT(d), id.vars = c("workerID","Age","Gender","Kids","Ed","Inc","Cons","RelAffil","LVOG","PVOG"),
           measure.vars = list(c("goodness_1","goodness_2","goodness_3","goodness_4","goodness_5",
                                 "goodness_6","goodness_7","goodness_8","goodness_9","goodness_10"),
                               c("harm_1_1","harm_2_1","harm_3_1","harm_4_1","harm_5_1",
                                 "harm_6_1","harm_7_1","harm_8_1","harm_9_1","harm_10_1"),
                               c("harm_1_2","harm_2_2","harm_3_2","harm_4_2","harm_5_2",
                                 "harm_6_2","harm_7_2","harm_8_2","harm_9_2","harm_10_2"),
                               c("harm_1_3","harm_2_3","harm_3_3","harm_4_3","harm_5_3",
                                 "harm_6_3","harm_7_3","harm_8_3","harm_9_3","harm_10_3"),
                               c("responsible_1","responsible_2","responsible_3","responsible_4","responsible_5",
                                 "responsible_6","responsible_7","responsible_8","responsible_9","responsible_10"),
                               c("intend_1","intend_2","intend_3","intend_4","intend_5",
                                 "intend_6","intend_7","intend_8","intend_9","intend_10"),
                               c("introspect_1","introspect_2","introspect_3","introspect_4","introspect_5",
                                 "introspect_6","introspect_7","introspect_8","introspect_9","introspect_10"),
                               c("trait_1_1","trait_2_1","trait_3_1","trait_4_1","trait_5_1",
                                 "trait_6_1","trait_7_1","trait_8_1","trait_9_1","trait_10_1"),
                               c("trait_1_2","trait_2_2","trait_3_2","trait_4_2","trait_5_2",
                                 "trait_6_2","trait_7_2","trait_8_2","trait_9_2","trait_10_2"),
                               c("trait_1_3","trait_2_3","trait_3_3","trait_4_3","trait_5_3",
                                 "trait_6_3","trait_7_3","trait_8_3","trait_9_3","trait_10_3"),
                               c("trait_1_4","trait_2_4","trait_3_4","trait_4_4","trait_5_4",
                                 "trait_6_4","trait_7_4","trait_8_4","trait_9_4","trait_10_4"),
                               c("trait_1_5","trait_2_5","trait_3_5","trait_4_5","trait_5_5",
                                 "trait_6_5","trait_7_5","trait_8_5","trait_9_5","trait_10_5"),
                               c("behave_1","behave_2","behave_3","behave_4","behave_5",
                                 "behave_6","behave_7","behave_8","behave_9","behave_10"),
                               c("Motive_1","Motive_2","Motive_3","Motive_4","Motive_5",
                                 "Motive_6","Motive_7","Motive_8","Motive_9","Motive_10"),
                               c("Forgiver_1","Forgiver_2","Forgiver_3","Forgiver_4","Forgiver_5",
                                 "Forgiver_6","Forgiver_7","Forgiver_8","Forgiver_9","Forgiver_10"),
                               c("forgive_1","forgive_2","forgive_3","forgive_4","forgive_5",
                                 "forgive_6","forgive_7","forgive_8","forgive_9","forgive_10")),
           variable.name = "scenario" , value.name = c("goodness", "harm_IF", "harm_DF", "harm_other", 
                                                       "responsible", "intend", "introspect","honest",
                                                       "fair", "courage", "generous", "humble", "behave",
                                                       "Motive", "Forgiver", "forgive"))[order(workerID)]

data$traits<-rowMeans(traits<-data.frame(data$honest,data$fair,data$courage,data$generous,data$humble))
psych::alpha(traits)
#.91
data$harm<-rowMeans(harm<-data.frame(data$harm_DF,data$harm_IF,data$harm_other))
psych::alpha(harm)

####goodness check####
####
####
####Estimates, SE, df, t, p
summary(re_ANOVA_g<-lmer(goodness ~ Motive + (1+Motive|scenario),data),REML=F)
#             Estimate Std. Error     df t value Pr(>|t|)    
# (Intercept)   2.3613     0.1159 9.0015   20.37 7.70e-09 ***
# Motive        3.2125     0.1480 8.9996   21.70 4.42e-09 ***

stdCoef.merMod <- function(object) {
  sdy <- sd(getME(object,"y"))
  sdx <- apply(getME(object,"X"), 2, sd)
  sc <- fixef(object)*sdx/sdy
  se.fixef <- coef(summary(object))[,"Std. Error"]
  se <- se.fixef*sdx/sdy
  return(data.frame(stdcoef=sc, stdse=se))
}
stdCoef.merMod(re_ANOVA_g)
#               stdcoef      stdse
# (Intercept) 0.0000000 0.00000000
# Motive      0.7368638 0.03395737

ggplot(data[is.na(data$goodness)==F,], aes(x = Motive, y = goodness)) +
  geom_line(aes(y = predict(re_ANOVA_g), group = scenario) )
icc(re_ANOVA_g)
#7% of the variance in motive goodness is due to between-scenario differences


####Main analyses and Table####
####
########Estimate, SE, t, p
summary(fit1<-lmer(introspect ~ Motive * Forgiver + (1|workerID)+ (1|scenario),data),REML=F)
#                   Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)        4.44338    0.11171   14.49983  39.774 3.26e-16 ***
# Motive            -0.51478    0.05241 4639.83657  -9.823  < 2e-16 ***
# Forgiver          -0.09694    0.05256 4640.19727  -1.844   0.0652 .  
# Motive:Forgiver    0.10464    0.07421 4637.39999   1.410   0.1586

stdCoef.merMod(fit1)
#                     stdcoef      stdse
# (Intercept)      0.00000000 0.00000000
# Motive          -0.16175783 0.01646746
# Forgiver        -0.03046108 0.01651539
# Motive:Forgiver  0.02845251 0.02017797
sim_slopes(fit1,pred = Motive, modx = Forgiver, data = data, jnplot=F)
interact_plot(fit1,pred = Motive, modx = Forgiver)
#marginal (basically ns) effect, but bad motives lead to particularly more introspection
#when asking God for forgiveness--Motive seems to be doing the heavy lifting


summary(fit1<-lmer(introspect ~ Motive * Forgiver +
                     harm_DF + harm_IF + harm_other + 
                     responsible + intend + 
                     Age + Gender + LVOG + PVOG + (1|workerID)+ (1|scenario),data),REML=F)
#                   Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)      3.051e+00  3.406e-01  5.516e+02   8.957  < 2e-16 ***
# Motive          -4.033e-02  6.179e-02  4.782e+03  -0.653  0.51394    
# Forgiver        -1.014e-01  5.168e-02  4.636e+03  -1.963  0.04976 *  
# harm_DF          9.837e-02  1.485e-02  4.538e+03   6.624 3.91e-11 ***
# harm_IF          1.047e-01  1.424e-02  2.425e+03   7.350 2.69e-13 ***
# harm_other       3.981e-02  1.424e-02  4.710e+03   2.795  0.00521 ** 
# responsible      3.132e-02  1.368e-02  4.947e+03   2.290  0.02209 *  
# intend           5.282e-02  1.166e-02  3.660e+03   4.530 6.08e-06 ***
# Age             -7.487e-03  3.113e-03  4.889e+02  -2.405  0.01655 *  
# Gender           6.921e-02  8.207e-02  4.868e+02   0.843  0.39949    
# LVOG             2.594e-02  4.281e-02  4.893e+02   0.606  0.54490    
# PVOG             7.644e-03  2.690e-02  4.917e+02   0.284  0.77645    
# Motive:Forgiver  1.013e-01  7.297e-02  4.632e+03   1.388  0.16507

stdCoef.merMod(fit1)
#                     stdcoef      stdse
# (Intercept)      0.000000000 0.00000000
# Motive          -0.012677434 0.01942120
# Forgiver        -0.031881038 0.01624467
# harm_DF          0.123170195 0.01859510
# harm_IF          0.129706579 0.01764661
# harm_other       0.044011776 0.01574484
# responsible      0.033482634 0.01462400
# intend           0.077548856 0.01711865
# Age             -0.062506086 0.02599194
# Gender           0.021814877 0.02586957
# LVOG             0.015875855 0.02620446
# PVOG             0.007463069 0.02626851
# Motive:Forgiver  0.027575889 0.01986096

sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "satterthwaite",
                  string.pred = " ", dv.labels = "Expected Introspection", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA4_1_introspection.doc")

#moral trait change
summary(fit1<-lmer(traits ~ Motive * Forgiver + (1|workerID)+ (1|scenario),data),REML=F)
#                  Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)        0.52651    0.04651   41.17792  11.319 3.22e-14 ***
# Motive             0.27346    0.03156 4607.40794   8.664  < 2e-16 ***
# Forgiver           0.10385    0.03165 4607.62121   3.281  0.00104 ** 
# Motive:Forgiver   -0.12552    0.04470 4605.39934  -2.808  0.00500 ** 

stdCoef.merMod(fit1)
#                     stdcoef      stdse
# (Intercept)      0.00000000 0.00000000
# Motive           0.13809267 0.01593863
# Forgiver         0.05244372 0.01598482
# Motive:Forgiver -0.05484071 0.01952739


sim_slopes(fit1,pred = Forgiver, modx = Motive, data = data, jnplot=F)
interact_plot(fit1,pred = Forgiver, modx = Motive)
#slightly (still sig) more positive moral character change for DF when Motives are bad
#no diff when motives are good
# SIMPLE SLOPES ANALYSIS 
# 
# Slope of Forgiver when Motive = 0.00 (0): 
# 
#   Est.   S.E.   t val.      p
# ------ ------ -------- ------
#   0.10   0.03     3.28   0.00
# 
# Slope of Forgiver when Motive = 1.00 (1): 
# 
#    Est.   S.E.   t val.      p
# ------- ------ -------- ------
#   -0.02   0.03    -0.69   0.49


summary(fit1<-lmer(traits ~ Motive * Forgiver + introspect +
                     harm_DF + harm_IF + harm_other + 
                     responsible + intend + 
                     Age + Gender + LVOG + PVOG + (1|workerID)+ (1|scenario),data),REML=F)
#                   Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)     -4.403e-01  2.284e-01  5.743e+02  -1.928 0.054349 .  
# Motive           2.309e-01  3.669e-02  4.496e+03   6.294 3.39e-10 ***
# Forgiver         1.172e-01  3.074e-02  4.586e+03   3.813 0.000139 ***
# introspect       1.511e-01  8.484e-03  4.881e+03  17.812  < 2e-16 ***
# harm_DF         -3.646e-03  9.034e-03  4.800e+03  -0.404 0.686489    
# harm_IF         -2.869e-02  8.117e-03  4.501e+02  -3.534 0.000451 ***
# harm_other      -4.191e-04  8.436e-03  2.759e+03  -0.050 0.960384    
# responsible     -5.704e-03  8.200e-03  4.662e+03  -0.696 0.486681    
# intend          -2.610e-02  6.751e-03  1.047e+03  -3.866 0.000118 ***
# Age             -6.516e-03  2.110e-03  4.837e+02  -3.088 0.002129 ** 
# Gender           5.729e-02  5.633e-02  4.815e+02   1.017 0.309655    
# LVOG             1.310e-01  2.978e-02  4.834e+02   4.399 1.34e-05 ***
# PVOG             1.356e-02  1.831e-02  4.859e+02   0.741 0.459268    
# Motive:Forgiver -1.390e-01  4.339e-02  4.582e+03  -3.203 0.001371 **

stdCoef.merMod(fit1)
sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "satterthwaite",
                  string.pred = " ", dv.labels = "Moral Character Change", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA4_2_traits.doc")

#still there!
sim_slopes(fit1,pred = Forgiver, modx = Motive, data = data, jnplot=F)
interact_plot(fit1,pred = Forgiver, modx = Motive)




#reoffense likelihood
summary(fit1<-lmer(behave ~ Motive * Forgiver + (1|workerID)+ (1|scenario),data),REML=F)
#                   Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)        3.82217    0.15820   11.64322  24.160 2.61e-11 ***
# Motive            -0.50564    0.05747 4649.34333  -8.798  < 2e-16 ***
# Forgiver          -0.19266    0.05765 4649.85568  -3.342 0.000839 ***
# Motive:Forgiver    0.15709    0.08140 4647.21831   1.930 0.053673 . 

stdCoef.merMod(fit1)
#                     stdcoef      stdse
# (Intercept)      0.00000000 0.00000000
# Motive          -0.14493487 0.01647329
# Forgiver        -0.05522209 0.01652512
# Motive:Forgiver  0.03896763 0.02019091

sim_slopes(fit1,pred = Forgiver, modx = Motive, data = data, jnplot=F)
interact_plot(fit1,pred = Forgiver, modx = Motive)
#when your motives are bad, you're less likely to reoffend after DF than IF
# SIMPLE SLOPES ANALYSIS 
# 
# Slope of Forgiver when Motive = 0.00 (0): 
# 
#    Est.   S.E.   t val.      p
# ------- ------ -------- ------
#   -0.19   0.06    -3.34   0.00
# 
# Slope of Forgiver when Motive = 1.00 (1): 
# 
#    Est.   S.E.   t val.      p
# ------- ------ -------- ------
#   -0.04   0.06    -0.62   0.54

summary(fit1<-lmer(behave ~ Motive * Forgiver + introspect +
                     harm_DF + harm_IF + harm_other + 
                     responsible + intend +
                     Age + Gender + LVOG + PVOG + (1|workerID)+ (1|scenario),data),REML=F)
#                   Estimate Std. Error         df t value Pr(>|t|)    
# (Intercept)      3.790e+00  3.891e-01  3.729e+02   9.740  < 2e-16 ***
# Motive          -5.523e-02  6.726e-02  4.774e+03  -0.821 0.411586    
# Forgiver        -2.122e-01  5.622e-02  4.625e+03  -3.775 0.000162 ***
# introspect      -1.520e-01  1.540e-02  4.961e+03  -9.866  < 2e-16 ***
# harm_DF          5.063e-02  1.620e-02  4.534e+03   3.126 0.001782 ** 
# harm_IF          3.678e-02  1.578e-02  4.360e+03   2.331 0.019814 *  
# harm_other       2.851e-02  1.554e-02  4.939e+03   1.835 0.066524 .  
# responsible      9.953e-03  1.495e-02  4.943e+03   0.666 0.505727    
# intend           1.536e-01  1.281e-02  4.629e+03  11.992  < 2e-16 ***
# Age              5.072e-03  3.361e-03  4.809e+02   1.509 0.131912    
# Gender          -2.476e-02  8.969e-02  4.781e+02  -0.276 0.782599    
# LVOG            -1.913e-01  4.743e-02  4.806e+02  -4.033 6.41e-05 ***
# PVOG             1.231e-01  2.917e-02  4.833e+02   4.221 2.90e-05 ***
# Motive:Forgiver  1.722e-01  7.935e-02  4.621e+03   2.170 0.030050 *

stdCoef.merMod(fit1)


sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "satterthwaite",
                  string.pred = " ", dv.labels = "Likelihood of Reoffense", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA4_3_reoffense.doc")



####Figures####
summarySE <- function(data, measurevar, groupvars=groupvar, na.rm=FALSE,
                      conf.interval=.95, .drop=TRUE) {
  
  # New version of length which can handle NA's: if na.rm==T, don't count them
  length2 <- function (x, na.rm=FALSE) {
    if (na.rm) sum(!is.na(x))
    else       length(x)
  }
  
  # This does the summary. For each group's data frame, return a vector with
  # N, mean, and sd
  datac <- ddply(data, groupvars, .drop=.drop,
                 .fun = function(xx, col) {
                   c(N    = length2(xx[[col]], na.rm=T),
                     mean = mean   (xx[[col]], na.rm=T),
                     sd   = sd     (xx[[col]], na.rm=T)
                   )
                 },
                 measurevar
  )
  
  # Rename the "mean" column    
  datac <- plyr::rename(datac, c("mean" = measurevar))
  
  datac$se <- datac$sd / sqrt(datac$N)  # Calculate standard error of the mean
  
  # Confidence interval multiplier for standard error
  # Calculate t-statistic for confidence interval: 
  # e.g., if conf.interval is .95, use .975 (above/below), and use df=N-1
  ciMult <- qt(conf.interval/2 + .5, datac$N-1)
  datac$ci <- datac$se * ciMult
  
  return(datac)
}
library(wesanderson)

data$Forgiver_F<-ifelse(data$Forgiver==1,"God","Human Forgiver")
data$Forgiver_F <- factor(data$Forgiver_F, levels = c("Human Forgiver", "God"))

data$Motive_F<-ifelse(data$Motive==1, "Good","Bad")
data$Motive_F <- factor(data$Motive_F, levels = c("Bad", "Good"))


d_sum_traits<-summarySE(data,measurevar = "traits",groupvars = c("Forgiver_F", "Motive_F"))
d_sum_behave<-summarySE(data,measurevar = "behave",groupvars = c("Forgiver_F", "Motive_F"))

plotcolors<-rev(wes_palette("Darjeeling1", 3, type = "discrete"))[1:2]

ggplot(data = d_sum_traits, aes(x = Forgiver_F, fill = Motive_F, 
                         y = traits,
                         ymin=traits-se,ymax=traits+se)) +
  geom_bar(stat = "identity",
           position = position_dodge(preserve="single"),
           color = "black")+
  geom_errorbar(position = position_dodge(.9,preserve="single"),
                width = 0.2) +
  scale_fill_manual(values = plotcolors) +
  labs(x = "Forgiver Condition", y = "Expected Moral Character Change", 
       fill = "Motive Condition") + 
  coord_cartesian(ylim=c(.1,1.5)) +
  theme_classic()


ggplot(data = d_sum_behave, aes(x = Forgiver_F, fill = Motive_F, 
                                y = behave,
                                ymin=behave-se,ymax=behave+se)) +
  geom_bar(stat = "identity",
           position = position_dodge(preserve="single"),
           color = "black")+
  geom_errorbar(position = position_dodge(.9,preserve="single"),
                width = 0.2) +
  scale_fill_manual(values = plotcolors) +
  labs(x = "Forgiver Condition", y = "Likelihood of Reoffense", 
       fill = "Motive Condition") + 
  coord_cartesian(ylim=c(1,7)) +
  theme_classic()


data2<-data[is.na(data$Gender)==F,]
data2<-data2[is.na(data2$PVOG)==F,]

data2$intro.pred<-predict(fit1)
d_sum_reflect<-summarySE(data2,measurevar = "intro.pred",groupvars = "Forgiver_F")

ggplot(data = d_sum_reflect, aes(x = Forgiver_F, 
                                 y = intro.pred,
                                 ymin=intro.pred-se,ymax=intro.pred+se
                         )) +
  geom_bar(stat = "identity",
           position = position_dodge(preserve="single"),
           color = "black",
           fill="#00A08A")+
 geom_errorbar(position = position_dodge(.9,preserve="single"),
               width = 0.2) +
  labs(x = "Forgiver Condition", y = "Expected Reflection") + 
  coord_cartesian(ylim=c(3,4.5)) +
  theme_classic()
