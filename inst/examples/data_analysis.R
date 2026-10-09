#----------------------------
#Statistical Analyses
#----------------------------

#So we want to carry out a few different analyses here.
#We need to evaluate the circadian data in the appropriate cycles (light/dark)
#We want to evaluate how overall energy expenditure changed
#Identifty if the proportion of TEE that REE is gets altered
#Correlation of food with EE
#Correlation of activity with EE
#Correlation of sleep with EE
#Role of temperature throughout, sex as well

library(lme4)
library(lmerTest)
library(dplyr)

dat <- sham_merged_subset

#Now let's confirm that we have the proper groups imported and length of data
dat %>%
  distinct(subject.id, sex, housing_temp) %>%
  count(sex, housing_temp)


dat %>%
  group_by(subject.id) %>%
  summarize(
  min_day = min(exp.day),
  max_day = max(exp.day)
  )

#Now let's view the shape of the data
  ggplot(dat,
         aes(exp.day,
             kcal_hr_M,
             color = housing_temp)) +
    geom_smooth() +
    facet_wrap(~sex)

  ggplot(dat,
         aes(exp.day,
             RER_M,
             color = housing_temp)) +
    geom_smooth() +
    facet_wrap(~sex)

#Initial model
library(lmerTest)

mod1 <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    exp.day +
    (1 | subject.id),
  data = dat
)
summary(mod1)
#So the above tests
## overall sex effects
## overall temp effects
## if adaptations occur across time

#BUt it isn't the most biologically relevant model
mod2 <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    exp.day +
    (1 + exp.day | subject.id),
  data = dat
)

#Let's compare the models
anova(mod1, mod2)

#So model 1 (Random intercept model) makes a few assumptions
## -each mouse has its own baseline metabolic rate
## -all mice adapt at the same rate over time
## BUTTTT that second assumption is probably untrue, so we have to create another model
# However, we get some useful information from model 1
  #males exhibit higher energy expenditure than females (which makes since bc they're larger)
  #thermoneutral housing significantly lowers energy expenditure (which we know and this is a sanity check)
  #we also see EE change a ton across the 14 day period (they were on XRB early on and group housed)
  ##However, the temporal adaptation trajector differs between RT and TN animals
  ##Finally, the acclimation trajectory differs between males and females depending on temperature
#SO this tells us there is a strong sex-dependent acclimation process

#SO WHY ISN'T THIS MODEL APPROPRIATE?
# that answer lies in the denominator degrees of freedom... exp.day df ~ 9972
#it ignores that the true experimental unit is the mouse and adaptation occurs at the individual level
#so it is probably overstating the evidence for temporal effects

#Thus, we must look to model 2 which is the random intercept + random slope model
mod2 <- lmer(
  kcal_hr_M ~
    sex * housing_temp * exp.day +
    (1 + exp.day | subject.id),
  data = dat
)

#here, each mouse is allowed ot have its own baseline EE AND own acclimation trajectory
#So it is more realistic for adapataion over time
##and that is backed up by the chi-squared value beign 218.67 with a p-value of 2.2x10e-16
#SO we see that individual variation in acclimation is statistically important and should be modeled

#In summary:
##Longitudinal energy expenditure was analyzed using
##linear mixed-effects models. Initial models included a
##random intercept for animal identity. Because individual
##mice may acclimate at different rates, models containing
##both random intercepts and random slopes for experimental
##day were subsequently evaluated. Inclusion of subject-specific
##slopes significantly improved model fit (likelihood ratio test
##χ² = 218.67, p < 0.0001), indicating substantial inter-individual
##variation in acclimation trajectories. Consequently, all primary
##analyses were performed using random intercept and random slope models.

#SO now let's fit the primary model:
dat$day_c <- scale(
  dat$exp.day,
  center = TRUE,
  scale = FALSE
)

mod_EE <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e6)
  )
)

anova(mod_EE)

#And bc acclimation is almost linear, let's fit it this way, too:
dat$day_factor <- factor(dat$exp.day)

mod_EE_factor <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    day_factor +
    (1 | subject.id),
  data = dat
)

anova(mod_EE_factor)

#SO our primary model is below to test acclimation trajectories
kcal_hr_M ~
  sex * housing_temp * day +
  (1 + day | subject.id)


#and the secondary one is here to test changes in substrate utilization
RER_M ~
  sex * housing_temp * day +
  (1 + day | subject.id)

#and this one tells us when accilmation occurs
kcal_hr_M ~
  sex * housing_temp * factor(day) +
  (1 | subject.id)

#while this one will tell us whether temp effects persist after accounting
#for body mass, activity, and feeding
kcal_hr_M ~
  sex * housing_temp * day +
  BodyMass_Mnz_QC +
  PedMeters_QC +
  FoodInA_QC +
  (1 + day | subject.id)
#the above is asking about body mass by NOT normalizing it... rather it is asking if housing temp still affects
##EE after accounting for the differences, not how much energy an expends relative to its size

#BUT Let's really compare them
mod_EE <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    exp.day +
    (1 + exp.day | subject.id),
  data = dat
)

mod_EE_mass <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    exp.day +
    BodyMass_Mnz_QC +
    (1 + exp.day | subject.id),
  data = dat
)

#So we can tell from the differences that body mass explains a lot of the variance
#BodyMass_Mnz_QC
#Estimate = 0.03934
#t = 21.5
#p < 2e-16
#We KNOW larger animals expend more energy
#We also know males are larger... so the question becomes
#Are males actually expending energy? Or would a mass matched female expend a similar amount?
#Once we add body mass into the model, we can see that males expend less energy when mass matched

#However, we are really interested in the physiology
#so this is probably the better model

kcal_hr_M ~
  sex * housing_temp * exp.day +
  (1 + exp.day | subject.id)
#Justification: Energy expenditure was analyzed without normalization to body mass, consistent with current indirect calorimetry recommendations. Longitudinal mixed-effects models were used to evaluate the effects of sex, housing temperature, and acclimation day.


#Then sensitivity analysis:
kcal_hr_M ~
  sex * housing_temp * exp.day +
  BodyMass_Mnz_QC +
  (1 + exp.day | subject.id)
#Justification: To determine whether observed treatment effects were independent of body size, models were repeated with body mass included as a covariate.


#But what about activity level?
mod_EE_activity <- lmer(
  kcal_hr_M ~
    sex *
    housing_temp *
    exp.day +
    PedMeters_QC +
    (1 + exp.day | subject.id),
  data = dat
)
#addresses:Are differences in EE due to true metabolic remodeling, or simply because mice move less at thermoneutrality?
#issue is that meters moved is a huge scale comapred to everything else
dat$PedMeters_z <- scale(dat$PedMeters_QC)

mod_EE_activity <- lmer(
  kcal_hr_M ~
    sex * housing_temp * exp.day +
    PedMeters_z +
    (1 + exp.day | subject.id),
  data = dat
)
#so now the change in kcal/hr per 1 standard deviation increase in activity.
#we can also center the day scale
dat$day_c <- scale(
  dat$exp.day,
  center = TRUE,
  scale = FALSE
)

dat$PedMeters_z <- scale(dat$PedMeters_QC)

#and really model activity
mod_EE_activity <- lmer(
  kcal_hr_M ~
    sex * housing_temp * day_c +
    PedMeters_z +
    (1 + day_c | subject.id),
  data = dat,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e6)
  )
)

#and since housing_tempTN remains really significant, Thermoneutrality alters metabolism independently of locomotor activity.

#we may also want to check correlations between data parameters
cor(
  dat[, c(
    "kcal_hr_M",
    "PedMeters_QC",
    "AllMeters_QC"
  )],
  use = "pairwise.complete.obs"
)

#So we can see that activity does predict EE bc for every 1SD increase in movement,
#Δ kcal_hr_M ≈ +0.011

#However, correlations were near 0
#This is because the correlation is averaging across:males and females, RT and TN mice, all days, all animals
#and ignores repeated measures.
#The mixed model asks a different question:

#When an individual mouse is more active than expected, is its EE higher than expected?
#The answer appears to be yes

#SO we can say
#To determine whether reduced energy expenditure at thermoneutrality was attributable to altered locomotor activity, movement (PedMeters_QC) was incorporated as a covariate in mixed-effects models. Locomotor activity was significantly associated with energy expenditure (P < 0.0001). However, the effect of housing temperature remained highly significant following activity adjustment (P < 0.0001), indicating that thermoneutral housing alters energy expenditure independently of differences in locomotor behavior.



#-------------------------------------
#circadian data time
#-------------------------------------

#REE model
#allows us to test if resting met rate differs bc of temperature, if there is a sex difference, and if REE adapts across days

mod_REE <- lmer(
  QR_EE_30 ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e6)
  )
)

summary(mod_REE)

#AEE model
#allows us to see the same as above but with active EE
mod_AEE <- lmer(
  QA_EE_15 ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e6)
  )
)

summary(mod_AEE)

#TEE model from total EE circadian
mod_TEE <- lmer(
  Tot_EE ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e6)
  )
)

summary(mod_TEE)

#proportion of REE and AEE of TEE
dat <- dat %>%
  mutate(
    REE_fraction = (QR_EE_30) / Tot_EE,
    AEE_fraction = (QA_EE_15) / Tot_EE
  )

mod_REEfrac <- lmer(
  REE_fraction ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat
)

mod_AEEfrac <- lmer(
  AEE_fraction ~
    sex *
    housing_temp *
    day_c +
    (1 + day_c | subject.id),
  data = dat
)


summary(mod_REEfrac)
summary(mod_AEEfrac)
