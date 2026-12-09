library(psych)
library(dplyr)
library(tidyverse)
library(skimr)
library(mediation)
library(lavaan)
library(interactions)
library(lm.beta)

d<-read_csv("24-08_CODED.csv")
#512
d<-d[is.na(d$FailRecall==T),]
#490

d$Cons_c<-d$Cons-mean(d$Cons)
d$Age_c<-d$Age-mean(d$Age)
psych::describe(d$Age)
#41.76, SD = 13.06

describeBy(d$Age, d$Gender)
#174 men, 314 women, 2 NB
d$Gender<-ifelse(d$Gender==99,NA,d$Gender)

describeBy(d$Age, d$RelAffil)
#313 Chrisitian, 104 Catholic, 63 Protestant, 10 Other

d$Condition<-ifelse(d$Forgiver==1&d$Motive==1,"Good DF",
                    ifelse(d$Forgiver==0&d$Motive==1,"Good IF",
                           ifelse(d$Forgiver==1&d$Motive==0,"Bad DF",
                                  ifelse(d$Forgiver==0&d$Motive==0,"Bad IF",NA))))

describeBy(d$Age,d$Condition)
#Good IF = 118, Good DF = 123, Bad IF = 18, Bad DF = 131


d$LVOF<-rowMeans(LVOF<-d[,grep("LVOF_",names(d))])
psych::alpha(LVOF)
#.96
describeBy(d$LVOF,d$Condition)
#god is more loving...
d$LVOF_c<-d$LVOF-mean(d$LVOF)

d$PVOF<-rowMeans(PVOF<-d[,grep("PVOF_",names(d))])
psych::alpha(PVOF)
#.90
describeBy(d$PVOF,d$Condition)
#...but no more punitive
d$PVOF_c<-d$PVOF-mean(d$PVOF)


harm<-data.frame(d$harm_forgiver,d$harm_other,d$harm_self)
psych::alpha(harm)
#should not be used as a composite
d$harm_forgiver_c<-d$harm_forgiver-mean(d$harm_forgiver)
d$harm_other_c<-d$harm_other-mean(d$harm_other)
d$harm_self_c<-d$harm_self-mean(d$harm_self)


good<-data.frame(d$good_1,8-d$good_2R,d$good_3)
psych::alpha(good)
#.88
d$good<-rowMeans(good,na.rm=T)
mean(d$good)
#3.90
d$good_c<-d$good-mean(d$good)
describeBy(d$good,d$Condition)
#

insight<-data.frame(d$insight_1,8-d$insight_2R,d$insight_3)
psych::alpha(insight)
#.86
d$insight<-rowMeans(insight,na.rm=T)
d$insight_c<-d$insight-mean(d$insight)
describeBy(d$insight,d$Condition)
#

forgive<-data.frame(d$forgive_1,8-d$forgive_2R,d$forgive_3,8-d$forgive_4R,d$forgive_5)
psych::alpha(forgive)
#.87
d$forgive<-rowMeans(forgive,na.rm=T)
d$forgive_c<-d$forgive-mean(d$forgive)
mean(d$forgive)
#5.49
describeBy(d$forgive,d$Condition)


close<-data.frame(d$close_1,d$close_2,d$close_3,d$close_4,d$close_5,
                  d$close_6,d$close_7,d$close_8,d$close_9)
psych::alpha(close)
#.97
d$close<-rowMeans(close,na.rm=T)
d$close_c<-d$close-mean(d$close)
describeBy(d$close,d$Condition)
#

d$ts_good<-rowMeans(ts<-data.frame(d$ts_1,d$ts_2,d$ts_3))
psych::alpha(ts)
#.98
describeBy(d$ts_good,d$Condition)
d$ts_good_c<-d$ts_good-mean(d$ts_good,na.rm=T)
mean(d$ts_good,na.rm=T)

d$repent<-rowMeans(repent<-data.frame(d$repent_1,d$repent_2,d$repent_3))
psych::alpha(repent)
#.96
describeBy(d$repent,d$Condition)
#
d$repent_c<-d$repent-mean(d$repent)


d$intend_c<-d$intend-mean(d$intend)
d$responsible_c<-d$responsible-mean(d$responsible)


####Insight####
summary(fit1<-lm(insight~Forgiver,d))
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  3.88277    0.08683   44.72   <2e-16 ***
# Forgiver     2.26815    0.12060   18.81   <2e-16 ***
lm.beta(fit1)
#0.6482471

summary(fit1<-lm(insight~Forgiver+good_c+
                   LVOF_c+PVOF_c+ts_good_c+repent_c+close_c+
                   Age_c+Gender,d))
#              Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  4.117350   0.123963  33.214  < 2e-16 ***
# Forgiver     1.822543   0.145417  12.533  < 2e-16 ***
# good_c       0.105247   0.032205   3.268  0.00116 ** 
# LVOF_c       0.164818   0.060356   2.731  0.00655 ** 
# PVOF_c       0.092983   0.046381   2.005  0.04555 *  
# ts_good_c    0.095438   0.045908   2.079  0.03816 *  
# repent_c     0.081632   0.032839   2.486  0.01327 *  
# close_c      0.092263   0.044371   2.079  0.03812 *  
# Age_c       -0.002742   0.004450  -0.616  0.53806    
# Gender       0.001891   0.119786   0.016  0.98741
lm.beta(fit1)
# (Intercept)    Forgiver      good_c      LVOF_c      PVOF_c   ts_good_c    repent_c     close_c 
#          NA  0.52053670  0.11407307  0.13369450  0.07682123  0.07869249  0.09584676  0.09138567 
#       Age_c      Gender 
# -0.02029353  0.00051814

sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "normal",
                  string.pred = " ", dv.labels = "Perceived Forgiver Insight", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA2_1_insight.doc")

####LVOF####
summary(fit1<-lm(LVOF~Forgiver,d))
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  4.91586    0.07864   62.51   <2e-16 ***
# Forgiver     1.49134    0.10922   13.65   <2e-16 ***
lm.beta(fit1)
#0.5257772 

summary(fit1<-lm(LVOF~Forgiver+good_c+
                   insight_c+PVOF_c+ts_good_c+repent_c+close_c+
                   Age_c+Gender,d))
#              Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  5.077834   0.094746  53.594  < 2e-16 ***
# Forgiver     1.119051   0.115337   9.702  < 2e-16 ***
# good_c      -0.062466   0.024345  -2.566  0.01060 *  
# insight_c    0.093392   0.034200   2.731  0.00655 ** 
# PVOF_c      -0.252611   0.033098  -7.632 1.27e-13 ***
# ts_good_c    0.045207   0.034652   1.305  0.19266    
# repent_c    -0.024100   0.024855  -0.970  0.33273    
# close_c      0.344097   0.029622  11.616  < 2e-16 ***
# Age_c        0.005711   0.003340   1.710  0.08799 .  
# Gender       0.045074   0.090146   0.500  0.61729


sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "normal",
                  string.pred = " ", dv.labels = "Loving Views of Forgiver", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA2_2_LVOF.doc")




####Forgiveness####
summary(fit1<-lm(forgive~Forgiver,d))
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  5.01864    0.07646  65.641   <2e-16 ***
# Forgiver     0.97427    0.10619   9.175   <2e-16 ***
lm.beta(fit1)
# (Intercept)    Forgiver 
#          NA   0.3835485


summary(fit1<-lm(forgive~Forgiver+insight+LVOF,d))
# Coefficients:
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  2.07819    0.21012   9.891  < 2e-16 ***
# Forgiver    -0.09241    0.12193  -0.758    0.449    
# insight      0.16017    0.03416   4.688 3.58e-06 ***
# LVOF         0.47165    0.03772  12.502  < 2e-16 ***
lm.beta(fit1)
# (Intercept)    Forgiver     insight        LVOF 
#          NA -0.03638023  0.22062914  0.52666135

summary(fit1<-lm(forgive~Forgiver+insight_c*good_c+LVOF_c,d))
#                   Estimate Std. Error t value Pr(>|t|)    
# (Intercept)       5.546349   0.076592  72.414  < 2e-16 ***
# Forgiver         -0.040883   0.121323  -0.337 0.736283    
# insight_c         0.143178   0.034067   4.203 3.14e-05 ***
# good_c            0.085463   0.023270   3.673 0.000267 ***
# LVOF_c            0.475322   0.037298  12.744  < 2e-16 ***
# insight_c:good_c -0.007238   0.012101  -0.598 0.550024
lm.beta(fit1)
#      (Intercept)         Forgiver        insight_c           good_c           LVOF_c 
#               NA      -0.01609462       0.19721925       0.12756938       0.53076656 
# insight_c:good_c 
#      -0.02056324

summary(fit1<-lm(forgive~Forgiver+insight_c*good_c+
                   LVOF_c+PVOF_c+ts_good_c+repent_c+close_c+
                   Age_c+Gender,d))
# Coefficients:
#                    Estimate Std. Error t value Pr(>|t|)    
# (Intercept)       5.4017130  0.0956253  56.488  < 2e-16 ***
# Forgiver          0.2067463  0.1217338   1.698 0.090097 .  
# insight_c         0.1184844  0.0332266   3.566 0.000399 ***
# good_c            0.0598028  0.0236404   2.530 0.011739 *  
# LVOF_c            0.2986401  0.0442582   6.748 4.39e-11 ***
# PVOF_c           -0.1324503  0.0338501  -3.913 0.000105 ***
# ts_good_c         0.1318974  0.0335339   3.933 9.63e-05 ***
# repent_c          0.0013403  0.0239833   0.056 0.955456    
# close_c           0.1098731  0.0324367   3.387 0.000764 ***
# Age_c            -0.0008909  0.0032382  -0.275 0.783349    
# Gender            0.0240331  0.0871456   0.276 0.782836    
# insight_c:good_c -0.0032942  0.0115970  -0.284 0.776489
lm.beta(fit1)
# (Intercept)     Forgiver      insight         good       LVOF_c       PVOF_c    ts_good_c 
#           NA  0.081431594  0.181129394  0.114295454  0.334071177 -0.150907448  0.149979029 
#     repent_c      close_c        Age_c       Gender insight:good 
#  0.002170248  0.150079953 -0.009093488  0.009079114 -0.032882898


sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "normal",
                  string.pred = " ", dv.labels = "Expected Forgiveness", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="TableA2_3_forgive.doc")





####insight and LVOF as simultaneous mediators####
library(lavaan)
library(semMediation)
path.2 <- 'insight ~ a1 * Forgiver + good + harm_self + harm_other+ harm_forgiver +
                     repent + close + ts_good + PVOF + responsible + intend +
                     Age + Gender
           LVOF ~ a2 * Forgiver + good + harm_self + harm_other+ harm_forgiver +
                  repent + close + ts_good + PVOF + responsible + intend +
                  Age + Gender
           forgive ~ cp * Forgiver + b1 * insight + b2 * LVOF + good + 
                     harm_self + harm_other+ harm_forgiver +
                     repent + close + ts_good + PVOF + responsible + intend +
                     Age + Gender
           
           #covariances
           LVOF~~insight
           Forgiver~~good
           Forgiver~~Forgiver
           good~~good

           indirect1 :=a1 * b1
           indirect2 :=a2 * b2
           direct := cp
           total := cp + indirect1 + indirect2
           prop := (indirect1 + indirect2)/total'

fsem2 <- sem(path.2, data = d)
summary(fsem2, fit.measures = T, standardized = T, rsquare = T,ci=T)
# Regressions:
#                    Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
#   insight ~                                                                               
#     Forgiver  (a1)    2.036    0.131   15.517    0.000    1.779    2.293    2.036    0.582
#     good              0.114    0.033    3.417    0.001    0.048    0.179    0.114    0.123
#     harm_self         0.059    0.037    1.598    0.110   -0.013    0.131    0.059    0.067
#     harm_othr        -0.014    0.035   -0.416    0.678   -0.082    0.053   -0.014   -0.016
#     hrm_frgvr         0.044    0.036    1.248    0.212   -0.025    0.114    0.044    0.050
#     repent            0.061    0.034    1.762    0.078   -0.007    0.128    0.061    0.071
#     close             0.143    0.038    3.730    0.000    0.068    0.219    0.143    0.142
#     ts_good           0.115    0.046    2.523    0.012    0.026    0.205    0.115    0.095
#     PVOF              0.041    0.044    0.944    0.345   -0.045    0.127    0.041    0.034
#     responsbl        -0.003    0.042   -0.070    0.944   -0.086    0.080   -0.003   -0.002
#     intend            0.056    0.037    1.534    0.125   -0.016    0.129    0.056    0.053
#     Age              -0.003    0.004   -0.722    0.470   -0.012    0.006   -0.003   -0.024
#     Gender            0.018    0.121    0.149    0.881   -0.219    0.255    0.018    0.005
#   LVOF ~                                                                                  
#     Forgiver  (a2)    1.343    0.099   13.549    0.000    1.149    1.537    1.343    0.473
#     good             -0.050    0.025   -1.982    0.047   -0.099   -0.001   -0.050   -0.067
#     harm_self        -0.007    0.028   -0.244    0.807   -0.061    0.048   -0.007   -0.009
#     harm_othr        -0.018    0.026   -0.707    0.480   -0.070    0.033   -0.018   -0.026
#     hrm_frgvr         0.030    0.027    1.119    0.263   -0.023    0.083    0.030    0.041
#     repent           -0.022    0.026   -0.856    0.392   -0.073    0.029   -0.022   -0.032
#     close             0.355    0.029   12.231    0.000    0.298    0.412    0.355    0.434
#     ts_good           0.062    0.035    1.782    0.075   -0.006    0.129    0.062    0.063
#     PVOF             -0.249    0.033   -7.516    0.000   -0.314   -0.184   -0.249   -0.254
#     responsbl         0.058    0.032    1.803    0.071   -0.005    0.120    0.058    0.056
#     intend           -0.016    0.028   -0.569    0.569   -0.070    0.039   -0.016   -0.018
#     Age               0.005    0.003    1.614    0.106   -0.001    0.012    0.005    0.049
#     Gender            0.029    0.091    0.314    0.753   -0.150    0.208    0.029    0.010
#   forgive ~                                                                               
#     Forgiver  (cp)    0.185    0.122    1.510    0.131   -0.055    0.425    0.185    0.073
#     insight   (b1)    0.136    0.032    4.252    0.000    0.073    0.199    0.136    0.187
#     LVOF      (b2)    0.297    0.042    7.011    0.000    0.214    0.380    0.297    0.332
#     good              0.019    0.024    0.809    0.419   -0.027    0.066    0.019    0.029
#     harm_self        -0.064    0.026   -2.495    0.013   -0.115   -0.014   -0.064   -0.101
#     harm_othr        -0.020    0.024   -0.843    0.399   -0.068    0.027   -0.020   -0.032
#     hrm_frgvr        -0.081    0.025   -3.250    0.001   -0.130   -0.032   -0.081   -0.125
#     repent            0.043    0.024    1.786    0.074   -0.004    0.091    0.043    0.070
#     close             0.113    0.031    3.666    0.000    0.053    0.174    0.113    0.155
#     ts_good           0.111    0.032    3.439    0.001    0.048    0.175    0.111    0.126
#     PVOF             -0.107    0.033   -3.292    0.001   -0.171   -0.043   -0.107   -0.122
#     responsbl         0.040    0.030    1.360    0.174   -0.018    0.099    0.040    0.044
#     intend            0.004    0.026    0.157    0.875   -0.047    0.055    0.004    0.005
#     Age               0.000    0.003    0.064    0.949   -0.006    0.006    0.000    0.002
#     Gender            0.035    0.085    0.415    0.678   -0.131    0.201    0.035    0.013
# 
# Covariances:
#                    Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
#  .insight ~~                                                                              
#    .LVOF              0.143    0.053    2.685    0.007    0.039    0.247    0.143    0.123
# 
# Variances:
#                    Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
#    .insight           1.539    0.099   15.604    0.000    1.346    1.733    1.539    0.503
#    .LVOF              0.878    0.056   15.604    0.000    0.768    0.988    0.878    0.436
#    .forgive           0.755    0.048   15.604    0.000    0.660    0.850    0.755    0.469
# 
# R-Square:
#                    Estimate
#     insight           0.497
#     LVOF              0.564
#     forgive           0.531
# 
# Defined Parameters:
#                    Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
#     indirect1         0.277    0.067    4.101    0.000    0.145    0.409    0.277    0.109
#     indirect2         0.399    0.064    6.227    0.000    0.273    0.524    0.399    0.157
#     direct            0.185    0.122    1.510    0.131   -0.055    0.425    0.185    0.073
#     total             0.860    0.099    8.711    0.000    0.667    1.054    0.860    0.339
#     prop              0.785    0.126    6.211    0.000    0.537    1.033    0.785    0.785



fsem2.std <- update(fsem2, std.lv = TRUE, std.ov = TRUE, meanstructure = TRUE) 
library(semTable)
semTable(list(fsem2,fsem2.std), 
         file = "Table_A2_4_path", paramSets = c("slopes", "intercepts", 
                                            "residualvariances", "residualcovariances", 
                                            "constructed"),
         columns = c("est","se","z","p"),
         varLabels = NULL, groups = NULL,
         type = "html", table.float = FALSE, caption = NULL,
         label = NULL, longtable = FALSE, print.results = FALSE)




####Why no moderation####
#1 - distribution of insight varies a lot by group
describeBy(d$insight, d$Forgiver)
d$Forgiver_F<-factor(d$Forgiver,levels=c(0,1),labels=c("IF","DF"))
library(ggplot2)
library(wesanderson)
plotcolors<-rev(wes_palette("Darjeeling1", 2, type = "discrete"))

ggplot(data=d, aes(x=insight, group=Forgiver_F, fill=Forgiver_F)) +
  geom_density(adjust=1.5, alpha=.6) +
  theme_classic()+
  scale_fill_manual(values = plotcolors)+
  coord_cartesian(ylim=c(0,.5))
  



ggplot(data=d, aes(x=insight, y=forgive, color=good_c)) +
  geom_jitter(aes(shape=Forgiver_F),alpha=.70,size=2) +
  theme_classic()+
  scale_color_gradientn(colours = plotcolors)
