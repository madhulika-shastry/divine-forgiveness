library(psych)
library(plyr)
library(dplyr)
library(tidyverse)
library(skimr)
library(mediation)
library(lavaan)
library(interactions)
library(lm.beta)

d<-read_csv("24-11_DATA.csv")
#490

psych::describe(d$Age)
#41.79, SD=14.21
describeBy(d$Age, group = d$Gender)
#226 men, 263 women, 1 NB
d$Gender<-ifelse(d$Gender==99,NA,d$Gender)
describeBy(d$Age, group = d$RelAffil)
#270 Christians, 123 Catholics, 79 protestant, 18 other christian


d$Condition<-ifelse(d$Forgiver==1&d$Motive==1,"Good DF",
                    ifelse(d$Forgiver==0&d$Motive==1,"Good IF",
                           ifelse(d$Forgiver==1&d$Motive==0,"Bad DF",
                                  ifelse(d$Forgiver==0&d$Motive==0,"Bad IF",NA))))

d$introspect_behave<-str_count(d$Prospective, "\\W+")+1

d$introspect_time<-ifelse(d$Condition=="Good DF", d$`Q60_Page Submit`,
                          ifelse(d$Condition=="Bad DF", d$`Q62_Page Submit`,
                                 ifelse(d$Condition=="Good IF", d$`Q61_Page Submit`,
                                        ifelse(d$Condition=="Bad IF",d$`Q65_Page Submit`,NA))))
boxplot(d$introspect_time)
d2<-d[d$introspect_time<1000,]
d$introspect_minutes<-d$introspect_time/60

d$SRIS<-rowMeans(SRIS<-data.frame(d$SRIS_1,d$SRIS_2,d$SRIS_3,d$SRIS_4,d$SRIS_5,d$SRIS_6),na.rm=T)
psych::alpha(SRIS)
#.94

d$PGIS<-rowMeans(PGIS<-data.frame(d$PGIS_1,d$PGIS_2,d$PGIS_3,d$PGIS_4),na.rm=T)
psych::alpha(PGIS)
#.94

d$wellbeing<-rowSums(WEMWBS<-data.frame(d$WEMWBS_1,d$WEMWBS_2,d$WEMWBS_3,d$WEMWBS_4,
                                         d$WEMWBS_5,d$WEMWBS_6,d$WEMWBS_7,d$WEMWBS_8,
                                         d$WEMWBS_9,d$WEMWBS_10,d$WEMWBS_11,d$WEMWBS_12,
                                         d$WEMWBS_13,d$WEMWBS_14),na.rm=T)
psych::alpha(WEMWBS)
#.94

harm<-data.frame(d$harm_forgiver,d$harm_other,d$harm_self)
psych::alpha(harm)
# .71; should not be used as a composite

good<-data.frame(d$good_1,8-d$good_2R,d$good_3)
psych::alpha(good)
#.89
d$good<-rowMeans(good,na.rm=T)

forgive<-data.frame(d$forgive_1,8-d$forgive_2R,d$forgive_3,8-d$forgive_4R,d$forgive_5)
psych::alpha(forgive)
#.89
d$forgive<-rowMeans(forgive,na.rm=T)
mean(d$forgive)
#5.73

close<-data.frame(d$close_1,d$close_2,d$close_3,d$close_4,d$close_5,
                  d$close_6,d$close_7,d$close_8,d$close_9)
psych::alpha(close)
#.97
d$close<-rowMeans(close,na.rm=T)


d$LVOF<-rowMeans(LVOF<-data.frame(d$LVOF_1,d$LVOF_2,d$LVOF_3,d$LVOF_4,d$LVOF_5,d$LVOF_6,d$LVOF_7))
psych::alpha(LVOF)
#.96

d$PVOF<-rowMeans(PVOF<-data.frame(d$PVOF_8,d$PVOF_9,d$PVOF_10,d$PVOF_11,d$PVOF_12,d$PVOF_13,d$PVOF_14))
psych::alpha(PVOF)
#.90



describeBy(d$good,d$Condition)
#115-128 per condition
#Motive manip seemed to work
describeBy(d$forgive,d$Condition)
#slight motive difference for both IF and DF, DF always more forgiving

describeBy(d$harm_forgiver,d$Condition)
#good motives = less harm, can harm God!
describeBy(d$harm_self,d$Condition)
#Bad DF = most harm to self
describeBy(d$harm_other,d$Condition)
#More harm to others in DF... victim since not forgiver?


d$wordcount_z<-scale(d$introspect_behave)[,1]
mean(d$wordcount_z)
var(d$wordcount_z)


####Analyses####
library(lavaan)

#moderate by perceived goodness of motives
d$good_c<-scale(d$good,center=T,scale=F)[,]

path.2 <- '
SRIS ~ x1.1*Forgiver + x2.1*good_c + x3.1*Forgiver:good_c
wordcount_z ~ x1.2*Forgiver + x2.2*good_c + x3.2*Forgiver:good_c
wellbeing ~ cp1.1*Forgiver + cp2.1*good_c + cp3.1*Forgiver:good_c + m1.1*SRIS + m2.1*wordcount_z
PGIS ~ cp1.2*Forgiver + cp2.2*good_c + cp3.2*Forgiver:good_c + m1.2*SRIS + m2.2*wordcount_z


#covariances
wordcount_z ~~ SRIS
PGIS ~~ wellbeing
Forgiver ~~ good_c

#Mean of centered moderator (for use in simple slopes)
good_c ~ good_c.mean*1
#Variance of centered moderator (for use in simple slopes)
good_c ~~ good_c.var*good_c

XM1BAD := (x1.1+x3.1*(good_c.mean-sqrt(good_c.var)))
indB_SRISwell := XM1BAD * m1.1

XM1GOOD := (x1.1+x3.1*(good_c.mean+sqrt(good_c.var)))
indG_SRISwell := XM1GOOD * m1.1

XM2BAD := (x1.2+x3.2*(good_c.mean-sqrt(good_c.var)))
indB_wordwell := XM2BAD * m2.1

XM2GOOD := (x1.2+x3.2*(good_c.mean+sqrt(good_c.var)))
indG_wordwell := XM2GOOD * m2.1


dirY1BAD := cp1.1+cp3.1*(good_c.mean-sqrt(good_c.var))
dirY1GOOD := cp1.1+cp3.1*(good_c.mean+sqrt(good_c.var))
totY1BAD := dirY1BAD + indB_SRISwell + indB_wordwell
totY1GOOD := dirY1GOOD + indG_SRISwell + indG_wordwell


indB_SRISPG := XM1BAD * m1.2
indG_SRISPG := XM1GOOD * m1.2

indB_wordPG := XM2BAD * m2.2
indG_wordPG := XM2GOOD * m2.2

dirY2BAD := cp1.2+cp3.2*(good_c.mean-sqrt(good_c.var))
dirY2GOOD := cp1.2+cp3.2*(good_c.mean+sqrt(good_c.var))
totY2BAD := dirY2BAD + indB_SRISPG + indB_wordPG
totY2GOOD := dirY2GOOD + indG_SRISPG + indG_wordPG

'
fsem2 <- sem(path.2, data = d,fixed.x=F)
summary(fsem2, fit.measures = T, standardized = T, rsquare = T,ci=T)
fsem2.std <- update(fsem2, std.lv = TRUE, std.ov = TRUE, meanstructure = TRUE) 

library(semTable)


semTable(list(fsem2,fsem2.std), 
         file = "Table_A5_1", paramSets = c("slopes", "intercepts", 
                                            "residualvariances", "residualcovariances", 
                                            "constructed"),
         columns = c("est","se","z","p"),
         varLabels = NULL, groups = NULL,
         type = "html", table.float = FALSE, caption = NULL,
         label = NULL, longtable = FALSE, print.results = TRUE)



path.3 <- '
SRIS ~ x1.1*Forgiver + x2.1*good_c + x3.1*Forgiver:good_c + harm_other + harm_self+harm_forgiver + 
                   responsible + intend + forgive + close +
                   Age + Gender + LVOF + PVOF
wordcount_z ~ x1.2*Forgiver + x2.2*good_c + x3.2*Forgiver:good_c + harm_other + harm_self+harm_forgiver + 
                   responsible + intend + forgive + close +
                   Age + Gender + LVOF + PVOF
wellbeing ~ cp1.1*Forgiver + cp2.1*good_c + cp3.1*Forgiver:good_c + m1.1*SRIS + m2.1*wordcount_z + harm_other + harm_self+harm_forgiver + 
                   responsible + intend + forgive + close +
                   Age + Gender + LVOF + PVOF
PGIS ~ cp1.2*Forgiver + cp2.2*good_c + cp3.2*Forgiver:good_c + m1.2*SRIS + m2.2*wordcount_z + harm_other + harm_self+harm_forgiver + 
                   responsible + intend + forgive + close +
                   Age + Gender + LVOF + PVOF


#covariances
wordcount_z ~~ SRIS
PGIS ~~ wellbeing
Forgiver ~~ good_c


#Mean of centered moderator (for use in simple slopes)
good_c ~ good_c.mean*1
#Variance of centered moderator (for use in simple slopes)
good_c ~~ good_c.var*good_c

indB_SRISwell := (x1.1+x3.1*(good_c.mean-sqrt(good_c.var))) * m1.1
indB_wordwell := (x1.2+x3.2*(good_c.mean-sqrt(good_c.var))) * m2.1
dirY1BAD := cp1.1+cp3.1*(good_c.mean-sqrt(good_c.var))
totY1BAD := dirY1BAD + indB_SRISwell + indB_wordwell

indB_SRISPG := (x1.1+x3.1*(good_c.mean-sqrt(good_c.var))) * m1.2
indB_wordPG := (x1.1+x3.1*(good_c.mean-sqrt(good_c.var))) * m2.2
dirY2BAD := cp1.2+cp3.2*(good_c.mean-sqrt(good_c.var))
totY2BAD := dirY2BAD + indB_SRISPG + indB_wordPG


indG_SRISwell := (x1.1+x3.1*(good_c.mean+sqrt(good_c.var))) * m1.1
indG_wordwell := (x1.2+x3.2*(good_c.mean+sqrt(good_c.var))) * m2.1
dirY1GOOD := cp1.1+cp3.1*(good_c.mean+sqrt(good_c.var))
totY1GOOD := dirY1GOOD + indG_SRISwell + indG_wordwell

indG_SRISPG := (x1.2+x3.2*(good_c.mean+sqrt(good_c.var))) * m1.2
indG_wordPG := (x1.2+x3.2*(good_c.mean+sqrt(good_c.var))) * m2.2
dirY2GOOD := cp1.2+cp3.2*(good_c.mean+sqrt(good_c.var))
totY2GOOD := dirY2GOOD + indG_SRISPG + indG_wordPG

'
fsem3 <- sem(path.3, data = d,fixed.x=F)
summary(fsem3, fit.measures = T, standardized = T, rsquare = T,ci=T)

# Regressions:
  #                  Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
  # SRIS ~                                                                                  
  #   Forgivr (x1.1)    0.150    0.154    0.973    0.331   -0.152    0.452    0.150    0.054
  #   good_c  (x2.1)   -0.032    0.028   -1.138    0.255   -0.088    0.023   -0.032   -0.047
  #   Frgvr:_ (x3.1)    0.030    0.044    0.689    0.491   -0.056    0.116    0.030    0.031
  #   hrm_thr           0.029    0.037    0.773    0.440   -0.044    0.101    0.029    0.042
  #   hrm_slf           0.189    0.037    5.147    0.000    0.117    0.261    0.189    0.276
  #   hrm_frg           0.029    0.035    0.842    0.400   -0.039    0.097    0.029    0.043
  #   rspnsbl           0.057    0.035    1.615    0.106   -0.012    0.125    0.057    0.068
  #   intend            0.022    0.036    0.604    0.546   -0.049    0.093    0.022    0.026
  #   forgive          -0.152    0.061   -2.517    0.012   -0.271   -0.034   -0.152   -0.139
  #   close             0.191    0.049    3.886    0.000    0.095    0.287    0.191    0.217
  #   Age              -0.008    0.004   -1.919    0.055   -0.016    0.000   -0.008   -0.082
  #   Gender            0.123    0.117    1.050    0.294   -0.107    0.353    0.123    0.045
  #   LVOF              0.001    0.070    0.008    0.993   -0.136    0.137    0.001    0.001
  #   PVOF              0.009    0.044    0.194    0.846   -0.078    0.095    0.009    0.009
  # wordcount_z ~                                                                           
  #   Forgivr (x1.2)   -0.225    0.120   -1.871    0.061   -0.461    0.011   -0.225   -0.110
  #   good_c  (x2.2)    0.093    0.022    4.216    0.000    0.050    0.136    0.093    0.182
  #   Frgvr:_ (x3.2)   -0.060    0.034   -1.747    0.081   -0.127    0.007   -0.060   -0.082
  #   hrm_thr           0.081    0.029    2.810    0.005    0.024    0.138    0.081    0.162
  #   hrm_slf          -0.005    0.029   -0.180    0.857   -0.061    0.051   -0.005   -0.010
  #   hrm_frg           0.023    0.027    0.851    0.395   -0.030    0.076    0.023    0.046
  #   rspnsbl           0.043    0.027    1.584    0.113   -0.010    0.097    0.043    0.071
  #   intend            0.030    0.028    1.051    0.293   -0.026    0.085    0.030    0.047
  #   forgive          -0.018    0.047   -0.382    0.702   -0.111    0.075   -0.018   -0.022
  #   close             0.049    0.038    1.271    0.204   -0.026    0.124    0.049    0.075
  #   Age              -0.002    0.003   -0.623    0.533   -0.008    0.004   -0.002   -0.028
  #   Gender            0.003    0.092    0.035    0.972   -0.176    0.183    0.003    0.002
  #   LVOF             -0.022    0.055   -0.400    0.689   -0.129    0.085   -0.022   -0.027
  #   PVOF             -0.011    0.035   -0.306    0.759   -0.078    0.057   -0.011   -0.015
  # wellbeing ~                                                                             
  #   Forgivr (c1.1)   -1.604    1.038   -1.546    0.122   -3.638    0.429   -1.604   -0.083
  #   good_c  (c2.1)    0.831    0.193    4.298    0.000    0.452    1.210    0.831    0.171
  #   Frgvr:_ (c3.1)   -0.107    0.295   -0.364    0.716   -0.687    0.472   -0.107   -0.015
  #   SRIS    (m1.1)    0.450    0.305    1.475    0.140   -0.148    1.048    0.450    0.064
  #   wrdcnt_ (m2.1)    0.291    0.391    0.746    0.456   -0.474    1.057    0.291    0.031
  #   hrm_thr          -0.598    0.249   -2.399    0.016   -1.086   -0.109   -0.598   -0.126
  #   hrm_slf          -0.216    0.252   -0.857    0.391   -0.711    0.278   -0.216   -0.045
  #   hrm_frg           0.263    0.233    1.128    0.260   -0.194    0.719    0.263    0.055
  #   rspnsbl           0.281    0.236    1.194    0.232   -0.180    0.743    0.281    0.048
  #   intend            0.162    0.244    0.667    0.505   -0.315    0.640    0.162    0.027
  #   forgive           2.479    0.408    6.070    0.000    1.679    3.280    2.479    0.320
  #   close             0.088    0.334    0.262    0.793   -0.567    0.742    0.088    0.014
  #   Age               0.013    0.028    0.471    0.637   -0.042    0.068    0.013    0.019
  #   Gender           -1.310    0.786   -1.666    0.096   -2.851    0.231   -1.310   -0.067
  #   LVOF              1.327    0.468    2.839    0.005    0.411    2.244    1.327    0.173
  #   PVOF             -0.281    0.296   -0.947    0.344   -0.861    0.300   -0.281   -0.043
  # PGIS ~                                                                                  
  #   Forgivr (c1.2)   -0.168    0.117   -1.432    0.152   -0.398    0.062   -0.168   -0.072
  #   good_c  (c2.2)   -0.054    0.022   -2.473    0.013   -0.097   -0.011   -0.054   -0.092
  #   Frgvr:_ (c3.2)    0.120    0.033    3.602    0.000    0.055    0.186    0.120    0.143
  #   SRIS    (m1.2)    0.397    0.035   11.506    0.000    0.330    0.465    0.397    0.468
  #   wrdcnt_ (m2.2)    0.002    0.044    0.049    0.961   -0.085    0.089    0.002    0.002
  #   hrm_thr           0.040    0.028    1.408    0.159   -0.016    0.095    0.040    0.069
  #   hrm_slf           0.038    0.029    1.336    0.182   -0.018    0.094    0.038    0.066
  #   hrm_frg           0.031    0.026    1.186    0.236   -0.020    0.083    0.031    0.054
  #   rspnsbl           0.053    0.027    1.971    0.049    0.000    0.105    0.053    0.075
  #   intend           -0.015    0.028   -0.539    0.590   -0.069    0.039   -0.015   -0.021
  #   forgive           0.027    0.046    0.581    0.561   -0.064    0.117    0.027    0.029
  #   close             0.022    0.038    0.584    0.559   -0.052    0.096    0.022    0.030
  #   Age              -0.001    0.003   -0.315    0.753   -0.007    0.005   -0.001   -0.012
  #   Gender           -0.076    0.089   -0.857    0.391   -0.251    0.098   -0.076   -0.033
  #   LVOF              0.105    0.053    1.979    0.048    0.001    0.208    0.105    0.113
  #   PVOF             -0.056    0.034   -1.665    0.096   -0.122    0.010   -0.056   -0.070



# Defined Parameters:
    #               Estimate  Std.Err  z-value  P(>|z|) ci.lower ci.upper   Std.lv  Std.all
    # XM1BAD            0.090    0.188    0.477    0.633   -0.279    0.458    0.090    0.024
    # indB_SRISwell     0.040    0.089    0.454    0.650   -0.134    0.215    0.040    0.002
    # XM1GOOD           0.210    0.166    1.270    0.204   -0.114    0.535    0.210    0.085
    # indG_SRISwell     0.095    0.098    0.962    0.336   -0.098    0.288    0.095    0.005
    # XM2BAD           -0.106    0.147   -0.721    0.471   -0.394    0.182   -0.106   -0.029
    # indB_wordwell    -0.031    0.060   -0.518    0.604   -0.148    0.086   -0.031   -0.001
    # XM2GOOD          -0.345    0.130   -2.662    0.008   -0.599   -0.091   -0.345   -0.192
    # indG_wordwell    -0.100    0.140   -0.718    0.473   -0.375    0.174   -0.100   -0.006
    # dirY1BAD         -1.391    1.261   -1.103    0.270   -3.862    1.081   -1.391   -0.067
    # dirY1GOOD        -1.819    1.121   -1.623    0.105   -4.016    0.378   -1.819   -0.098
    # totY1BAD         -1.381    1.264   -1.093    0.274   -3.858    1.096   -1.381   -0.067
    # totY1GOOD        -1.825    1.113   -1.639    0.101   -4.007    0.357   -1.825   -0.099
    # indB_SRISPG       0.036    0.075    0.476    0.634   -0.111    0.182    0.036    0.011
    # indG_SRISPG       0.084    0.066    1.262    0.207   -0.046    0.213    0.084    0.040
    # indB_wordPG      -0.000    0.005   -0.048    0.961   -0.009    0.009   -0.000   -0.000
    # indG_wordPG      -0.001    0.015   -0.048    0.961   -0.031    0.029   -0.001   -0.000
    # dirY2BAD         -0.408    0.143   -2.844    0.004   -0.689   -0.127   -0.408   -0.215
    # dirY2GOOD         0.073    0.128    0.568    0.570   -0.178    0.323    0.073    0.072
    # totY2BAD         -0.372    0.162   -2.303    0.021   -0.689   -0.055   -0.372   -0.204
    # totY2GOOD         0.155    0.143    1.090    0.276   -0.124    0.435    0.155    0.111


fsem3.std <- update(fsem3, std.lv = TRUE, std.ov = TRUE, meanstructure = TRUE) 
semTable(list(fsem3,fsem3.std), 
         file = "Table_A5_2", paramSets = c("slopes", "intercepts", 
                                            "residualvariances", "residualcovariances", 
                                            "constructed"),
         columns = c("est","se","z","p"),
         varLabels = NULL, groups = NULL,
         type = "html", table.float = FALSE, caption = NULL,
         label = NULL, longtable = FALSE, print.results = FALSE)




##Personal Growth Intentions
summary(fit1<-lm(PGIS~Forgiver*good,d))
#               Estimate Std. Error t value Pr(>|t|)    
# (Intercept)    6.03926    0.15355  39.330  < 2e-16 ***
# Forgiver      -0.47559    0.22387  -2.124 0.034137 *  
# good          -0.14303    0.03665  -3.903 0.000108 ***
# Forgiver:good  0.13967    0.05244   2.663 0.007993 **




recall.emm<-emmeans(fit1, ~ Forgiver|good, at = list(good = c(1.783418,3.778459,5.773501)))
plot(recall.emm, comparisons = TRUE)
summary(recall.emm)

recall.emm<-emmeans(fit1, ~ good|Forgiver, at = list(good = c(1.783418,3.778459,5.773501)))
plot(recall.emm, comparisons = TRUE)
summary(recall.emm)




summary(fit1<-lm(PGIS~good*Forgiver+
                   harm_other+harm_self+harm_forgiver+ 
                   responsible+intend+forgive+close+
                   Age+Gender+LVOF+PVOF+
                   SRIS+introspect_behave,d))
# Coefficients:
#                     Estimate Std. Error t value Pr(>|t|)    
# (Intercept)        2.567e+00  4.310e-01   5.956 5.06e-09 ***
# good              -5.416e-02  3.321e-02  -1.631  0.10366    
# Forgiver          -6.229e-01  2.220e-01  -2.806  0.00522 ** 
# harm_other         3.974e-02  2.894e-02   1.373  0.17025    
# harm_self          3.815e-02  2.950e-02   1.293  0.19649    
# harm_forgiver      3.125e-02  2.739e-02   1.141  0.25448    
# responsible        5.257e-02  2.723e-02   1.931  0.05414 .  
# intend            -1.485e-02  2.811e-02  -0.528  0.59751    
# forgive            2.686e-02  4.714e-02   0.570  0.56914    
# close              2.210e-02  3.857e-02   0.573  0.56693    
# Age               -9.970e-04  3.224e-03  -0.309  0.75729    
# Gender            -7.630e-02  9.079e-02  -0.840  0.40110    
# LVOF               1.047e-01  5.403e-02   1.939  0.05314 .  
# PVOF              -5.584e-02  3.415e-02  -1.635  0.10265    
# SRIS               3.974e-01  3.516e-02  11.304  < 2e-16 ***
# introspect_behave  5.008e-05  1.051e-03   0.048  0.96201    
# good:Forgiver      1.205e-01  4.606e-02   2.616  0.00919 **

sim_slopes(fit1, pred=Forgiver, modx=good, data=d)
sjPlot::tab_model(fit1,show.std = T,show.stat = T,
                  show.se = T,df.method = "satterthwaite",
                  string.pred = " ", dv.labels = "Personal Growth Intentions", string.est = "b",
                  string.std = "β",string.se = "SE",string.stat = "t-value",
                  col.order=c("est","se","std.est","stat","p"),digits=2,digits.p=3,
                  file="Table5_1_reoffense.doc")


plot2way<-interact_plot(fit1, pred=Forgiver, modx=good, data=d)
library(wesanderson)
plotcolors2<-c("#00A08A","#F2AD00","#FF0000")
data2way<-plot2way$data

ggplot(data2way,
       aes(x=Forgiver, y=PGIS, colour=modx_group, linetype=modx_group))+
  geom_smooth(method="lm",se=F)+
  theme_classic()+
  scale_color_manual(values=plotcolors2)+
  coord_cartesian(ylim=c(4,6))

