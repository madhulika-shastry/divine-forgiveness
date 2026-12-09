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
d<-read_csv("24-01_CLEAN.csv")
#501
d$incorrect<-rowSums(data.frame(abs(d$disclose_chk_1-d$Disclose_1),abs(d$disclose_chk_2-d$Disclose_2),
                                abs(d$disclose_chk_3-d$Disclose_3),abs(d$disclose_chk_4-d$Disclose_4),
                                abs(d$disclose_chk_5-d$Disclose_5),abs(d$disclose_chk_6-d$Disclose_6),
                                abs(d$disclose_chk_7-d$Disclose_7),abs(d$disclose_chk_8-d$Disclose_8),
                                abs(d$disclose_chk_9-d$Disclose_9),abs(d$disclose_chk_10-d$Disclose_10)),
                     na.rm=T)
max(d$incorrect)
min(d$incorrect)
d2<-d[d$incorrect<3,]
#496 left after we excluded participants who answered more than 2/10 comprehension checks incorrectly


describeBy(d2$Age,d2$Gender)
#248 Women, 246 Men, 2 non-binary
psych::describe(d2$Age)
#M=42.26, SD=14.07
describeBy(d2$Age,d2$RelAffil)
#268 Christian, 138 Catholic, 73 Protestant, 
#17 Other Christian (4 LDS (i.e., Mormon), 3 Non-denominational, 2 Baptist, 2 Lutheran,
#2 Orthodox Christians, 1 Anglican, 1 Evangelical, 1 Pentecostal, 1 Unitarian Universalist)







d2$LVOG<-rowMeans(LVOG<-data.frame(d2$LVOG_1,d2$LVOG_2,d2$LVOG_3,d2$LVOG_4,d2$LVOG_5,d2$LVOG_6,d2$LVOG_7))
psych::alpha(LVOG)
#.93

d2$PVOG<-rowMeans(PVOG<-data.frame(d2$PVOG_8,d2$PVOG_9,d2$PVOG_10,d2$PVOG_11,d2$PVOG_12,d2$PVOG_13,d2$PVOG_14))
psych::alpha(PVOG)
#.91


d2$Gender<-d2$Gender-1
d2$Gender<-ifelse(d2$Gender==2,NA,d2$Gender)





library(data.table)
data<-melt(setDT(d2), id.vars = c("workerID","Age","Gender","Kids","Ed","Inc","Cons","RelAffil","LVOG","PVOG"),
           measure.vars = list(c("disclose_chk_1","disclose_chk_2","disclose_chk_3","disclose_chk_4","disclose_chk_5",
                                 "disclose_chk_6","disclose_chk_7","disclose_chk_8","disclose_chk_9","disclose_chk_10"), 
                               c("goodness_1","goodness_2","goodness_3","goodness_4","goodness_5",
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
                               c("sincere_1","sincere_2","sincere_3","sincere_4","sincere_5",
                                 "sincere_6","sincere_7","sincere_8","sincere_9","sincere_10"),
                               c("god_forgive_1","god_forgive_2","god_forgive_3","god_forgive_4","god_forgive_5",
                                 "god_forgive_6","god_forgive_7","god_forgive_8","god_forgive_9","god_forgive_10"),
                               c("other_forgive_1","other_forgive_2","other_forgive_3","other_forgive_4","other_forgive_5",
                                 "other_forgive_6","other_forgive_7","other_forgive_8","other_forgive_9","other_forgive_10"),
                               c("Motive_1","Motive_2","Motive_3","Motive_4","Motive_5",
                                 "Motive_6","Motive_7","Motive_8","Motive_9","Motive_10"),
                               c("Disclose_1","Disclose_2","Disclose_3","Disclose_4","Disclose_5",
                                 "Disclose_6","Disclose_7","Disclose_8","Disclose_9","Disclose_10")),
           variable.name = "scenario" , value.name = c("disclose_chk","goodness", "harm_IF", "harm_DF", "harm_other", 
                                                       "responsible", "intend", "sincere","god_forgive",
                                                       "other_forgive","Motive","Disclose"))[order(workerID)]


data2<-data %>%
  gather(key = "forgiver", value = "forgiveness", "god_forgive":"other_forgive")

data2$divine<-ifelse(data2$forgiver=="god_forgive",1,0)






####goodness check####
####
####
####Estimates, SE, df, t, p
summary(re_ANOVA_g<-lmer(goodness ~ Motive + (1+Motive|scenario),data2),REML=F)
#Random effects:
#Groups   Name        Variance Std.Dev.   Corr 
# scenario (Intercept) 0.1624   0.4030        
# Motive               0.1118   0.3343   -0.48  ####slope variance here!
# Residual             1.8446   1.3581        
# Number of obs: 9920, groups:  scenario, 10
# 
# Fixed effects:
#                  b         SE     df       t   p-value    
# (Intercept)   2.2867     0.1289 9.0005   17.74  2.6e-08 ***
# Motive        3.4930     0.1092 9.0000   32.00  1.4e-10 ***
stdCoef.merMod <- function(object) {
  sdy <- sd(getME(object,"y"))
  sdx <- apply(getME(object,"X"), 2, sd)
  sc <- fixef(object)*sdx/sdy
  se.fixef <- coef(summary(object))[,"Std. Error"]
  se <- se.fixef*sdx/sdy
  return(data.frame(stdcoef=sc, stdse=se))
}
stdCoef.merMod(re_ANOVA_g)
#               B         stdse
# (Intercept) 0.0000000 0.00000000
# Motive      0.7784665 0.02433086   

ggplot(data2, aes(x = Motive, y = goodness)) +
  geom_line(aes(y = predict(re_ANOVA_g), group = scenario) )
icc(re_ANOVA_g)
#8% of the variance in motive goodness is due to between-scenario differences




##harm to parties across scenarios

summary(fit_harm_IF<-lmer(harm_IF ~ Motive*Disclose + (1|scenario) + (1|workerID),data2),REML=F)
interactions::sim_slopes(fit_harm_IF,pred = Motive, modx = Disclose, data = data2, jnplot=F)
interact_plot(fit_harm_IF,pred = Motive, modx = Disclose, data = data2)
groupmeans <- aggregate(cbind(harm_IF)~scenario*Motive,data2,mean)

summary(fit_harm_DF<-lmer(harm_DF ~ Motive*Disclose + (1|scenario) + (1|workerID),data2),REML=F)
groupmeans <- aggregate(cbind(harm_DF)~scenario*Motive,data2,mean)

summary(fit_harm_other<-lmer(harm_other ~ Motive*Disclose + (1|scenario) + (1|workerID),data2),REML=F)
groupmeans <- aggregate(cbind(harm_other)~scenario*Motive,data2,mean)


####Main analyses and Table####
####
########Estimate, SE, t, p
summary(fit5<-lmer(forgiveness ~ divine*Motive*Disclose + harm_DF + harm_IF + harm_other + 
                     responsible + intend + 
                     Age + Gender + LVOG + PVOG + (1|workerID) + (1|scenario),data2),REML=F)
# Random effects:
# Groups   Name        Variance Std.Dev.
# workerID (Intercept) 0.37408  0.6116  
# scenario (Intercept) 0.02708  0.1646  
# Residual             1.27262  1.1281  
# Number of obs: 9880, groups:  workerID, 494; scenario, 10
# 
# Fixed effects:
#                         Estimate (b)  SE         df         t        p-value    
#   (Intercept)             3.083e+00  2.549e-01  5.554e+02  12.094  < 2e-16 ***
#   divine                  1.946e+00  4.575e-02  9.361e+03  42.529  < 2e-16 ***
#   Motive                  7.989e-01  5.097e-02  9.683e+03  15.676  < 2e-16 ***
#   Disclose                1.960e-01  4.659e-02  9.510e+03   4.206 2.62e-05 ***
#   harm_DF                -4.616e-02  1.001e-02  7.919e+03  -4.610 4.08e-06 ***
#   harm_IF                -1.717e-01  9.223e-03  4.525e+03 -18.614  < 2e-16 ***
#   harm_other             -1.783e-02  9.830e-03  8.947e+03  -1.814  0.06975 .  
#   responsible            -1.323e-02  8.645e-03  9.818e+03  -1.530  0.12606    
#   intend                 -4.841e-02  7.455e-03  6.476e+03  -6.493 9.03e-11 ***
#   Age                     7.179e-03  2.180e-03  4.879e+02   3.293  0.00106 ** 
#   Gender                 -2.385e-02  6.119e-02  4.863e+02  -0.390  0.69686    
#   LVOG                    3.117e-01  3.367e-02  4.852e+02   9.256  < 2e-16 ***
#   PVOG                    3.810e-02  1.917e-02  4.848e+02   1.987  0.04749 *  
#   divine:Motive          -6.213e-01  6.444e-02  9.361e+03  -9.642  < 2e-16 ***
#   divine:Disclose        -3.678e-02  6.438e-02  9.361e+03  -0.571  0.56779    
#   Motive:Disclose         5.977e-01  6.575e-02  9.509e+03   9.091  < 2e-16 ***
#   divine:Motive:Disclose -6.806e-01  9.080e-02  9.361e+03  -7.496 7.20e-14 ***


########
########
########B stat

stdCoef.merMod(fit5)
#                         B             stdse
# (Intercept)             0.000000000 0.000000000
# divine                  0.585274874 0.013761829
# Motive                  0.240317387 0.015330320
# Disclose                0.058942794 0.014013103
# harm_DF                -0.052942001 0.011483351
# harm_IF                -0.205352770 0.011031951
# harm_other             -0.017232522 0.009501097
# responsible            -0.013510805 0.008830809
# intend                 -0.067712396 0.010428394
# Age                     0.060819286 0.018469888
# Gender                 -0.007174048 0.018404723
# LVOG                    0.171207734 0.018496742
# PVOG                    0.036474290 0.018356942
# divine:Motive          -0.162129602 0.016815755
# divine:Disclose        -0.009604200 0.016810168
# Motive:Disclose         0.156201712 0.017182581
# divine:Motive:Disclose -0.135974093 0.018140366


########
########
########Random Effects for table
tab_model(fit5)
#Random Effects
#σ2	Residual Variance 1.27
#τ00 Between-Participant	0.37
#τ00 Between-scenario	0.03
#ICC	0.24
#N participant	494
#N scenario	10
#Observations	9880
#Marginal R2  0.402
#Conditional R2	  0.545

####Simple Slopes####
library(interactions)
sim_slopes(fit5,pred = Motive, modx = Disclose, mod2 = divine, data = data2, jnplot=F)
#██████████████████████████████████ Interpersonal Forgiveness █████████████████████████████████ 

# SIMPLE SLOPES ANALYSIS 
# 
# Slope of Motive when Disclose = 0.00 (0): 
#   
#   Est.   S.E.   t val.      p
# ------ ------ -------- ------
#   0.80   0.05    15.68   0.00
# 
# Slope of Motive when Disclose = 1.00 (1): 
#   
#   Est.   S.E.   t val.      p
# ------ ------ -------- ------
#   1.40   0.05    27.40   0.00
# 
# ██████████████████████████████████ Divine Forgiveness █████████████████████████████████ 
# 
# SIMPLE SLOPES ANALYSIS 
# 
# Slope of Motive when Disclose = 0.00 (0): 
#   
#   Est.   S.E.   t val.      p
# ------ ------ -------- ------
#   0.18   0.05     3.49   0.00
# 
# Slope of Motive when Disclose = 1.00 (1): 
#   
#   Est.   S.E.   t val.      p
# ------ ------ -------- ------
#   0.09   0.05     1.86   0.06
interact_plot(fit5,pred=Motive,modx = Disclose, mod2 = divine)

sim_slopes(fit5,pred = Disclose, modx = Motive, mod2 = divine, data = data2, jnplot=F)




####Figure####
summarySE <- function(data=d, measurevar, groupvars=groupvar, na.rm=FALSE,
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
                   c(N    = length2(xx[[col]], na.rm=na.rm),
                     mean = mean   (xx[[col]], na.rm=na.rm),
                     sd   = sd     (xx[[col]], na.rm=na.rm)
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

data2$divine_F<-ifelse(data2$divine==1,"God","Human Forgiver")
data2$divine_F <- factor(data2$divine_F, levels = c("Human Forgiver", "God"))
data2$Disclose_F<-ifelse(data2$Disclose==1,"Disclosed","Hid")
data2$Disclose_F <- factor(data2$Disclose_F, levels = c("Hid", "Disclosed"))
data2$Motive_F<-ifelse(data2$Motive==1, "Good","Bad")
data2$Motive_F <- factor(data2$Motive_F, levels = c("Bad", "Good"))



d_sum<-summarySE(data2,measurevar = "forgiveness",groupvars = c("divine_F", "Motive_F", "Disclose_F"))
plotcolors<-rev(wes_palette("Darjeeling1", 3, type = "discrete"))[1:2]

ggplot(data = d_sum, aes(x = Disclose_F, fill = Motive_F, 
                         y = forgiveness,
                         ymin=forgiveness-se,ymax=forgiveness+se)) +
  geom_bar(stat = "identity",
                   position = position_dodge(preserve="single"),
                   color = "black")+
  geom_errorbar(position = position_dodge(.9,preserve="single"),
                width = 0.2) +
  scale_fill_manual(values = plotcolors) +
  labs(x = "Disclosure Condition", y = "Expectations of Forgiveness", 
       fill = "Motive Condition") + 
  coord_cartesian(ylim=c(1,7)) +
  facet_wrap(~ divine_F) +
  theme_classic()

library(sjPlot)
sjPlot::tab_model(fit5,show.std = T,show.stat = T,
                  show.se = T,df.method = "normal",
                  string.pred = " ", dv.labels = "Expected Forgiveness", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="Table1_1_forgive.doc")
