#### EFA via mirt package ####

library(mirt)

combo_wide = combo_wide %>% na.omit()

## Traditional

# Single Factor

prif_uni = mirt(data = select(combo_wide, R1S:V4S), 
                model = 1,
                guess = 0,
                method = "MHRM")

prif_uni

summary(prif_uni, rotate = "geominQ")
M2(prif_uni)

# Two Factor

prif_exp = mirt(data = select(combo_wide, R1S:V4S), 
                model = 2,
                guess = 0,
                method = "MHRM")

prif_exp

summary(prif_exp, rotate = "geominQ")
M2(prif_exp)

# Three Factor

prif_exp3 = mirt(data = select(combo_wide, R1S:V4S), 
                 model = 3,
                 guess = 0,
                 method = "MHRM")

prif_exp3

summary(prif_exp3, rotate = "geominQ")
M2(prif_exp3)

# Four Factor

prif_exp4 = mirt(data = select(combo_wide, R1S:V4S), 
                 model = 4,
                 guess = 0,
                 method = "MHRM")

print(prif_exp4)

summary(prif_exp4, rotate = "geominQ")
M2(prif_exp4, QMC=TRUE)

anova(prif_uni, prif_exp, prif_exp3, prif_exp4)

# Bifactor

prif_bfactor = bfactor(data = select(combo_wide, R1S:V4S),
                       model = c(2, 2, 3, 2, 1, 1, 3, 3, 3, 3, 1, 1),
                       TOL = .001,
                       control = list(NCYCLES = 1000))

prif_bfactor

anova(prif_exp3, prif_bfactor)

rm(prif_bfactor)

#### Best Fitting Model ####

summary(prif_exp3, rotate = "geominQ")
coef(prif_exp3)
residuals(prif_exp3)
itemfit(prif_exp3, p.adjust = "holm")

itemfit(prif_exp3, S_X2.plot = 2)

#### Multiple Group Invariance Testing ####

prif_configural = multipleGroup(data = select(combo_wide, R1S:V4S), 
                                model = 3,
                                group = combo_wide$country,
                                technical = list(NCYCLES = 4000),
                                control = list(tol = 0.001, maxit = 100),
                                method = "SEM",
                                SE = TRUE)

prif_metric = multipleGroup(data = select(combo_wide, R1S:V4S), 
                            model = 3,
                            group = combo_wide$country,
                            invariance = c("slopes"),
                            method = "MHRM")

prif_scalar = multipleGroup(data = select(combo_wide, R1S:V4S), 
                            model = 3,
                            group = combo_wide$country,
                            invariance = c('slopes', 'intercepts', 'free_var'),
                            method = "MHRM")

prif_strict = multipleGroup(data = select(combo_wide, R1S:V4S), 
                            model = 3,
                            group = combo_wide$country,
                            invariance = c('slopes', 'intercepts'),
                            method = "MHRM")

anova(prif_strict,
      prif_scalar,
      prif_metric,
      prif_configural)

M2(prif_configural)
M2(prif_metric)
M2(prif_scalar)
M2(prif_strict)

#### Differential Item Functioning ####

itemnames = colnames(combo_wide %>% select(R1S:V4S))

ref_model = multipleGroup(data = select(combo_wide, R1S:V4S), 
                          model = 3,
                          group = combo_wide$country,
                          technical = list(NCYCLES = 4000),
                          control = list(tol = 0.001, maxit = 100),
                          method = "SEM",
                          SE = TRUE,
                          invariance = c("free_means", "free_var", itemnames))

est_models = vector('list', length(itemnames))

for(i in 1:length(itemnames))
  est_models[[i]] = multipleGroup(data = select(combo_wide, R1S:V4S), 
                                  model = 3,
                                  group = combo_wide$country,
                                  technical = list(NCYCLES = 4000),
                                  control = list(tol = 0.001, maxit = 100),
                                  method = "SEM",
                                  SE = TRUE,
                                  invariance=c('free_means', 'free_var', itemnames[-i]))

(anovas = lapply(est_models, function(x, ref_model) anova(ref_model, x),
                 ref_model=ref_model))

p = do.call(rbind, lapply(anovas, function(x) x[2, 'p']))
p.adjust(p, method = 'holm')

