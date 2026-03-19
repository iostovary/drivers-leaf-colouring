manual_models <- manual_models_input %>%
  mutate(
    ref_imp_int_a = map(data, safely(~ lme(fixed = leaf_colouring ~ T.C + T.E,
                                           random = ~1 | METEO_ID, data = ., method="ML", correlation = autoregression_simple, na.action = na.omit))),
    ref_imp_int_b = map(data, safely(~ lme(fixed = leaf_colouring ~ T.C + T.D,
                                           random = ~1 | METEO_ID, data = ., method="ML", correlation = autoregression_simple, na.action = na.omit))),
    ref_imp_int_c = map(data, safely(~ lme(fixed = leaf_colouring ~ T.B + T.E,
                                           random = ~1 | METEO_ID, data = ., method="ML", correlation = autoregression_simple, na.action = na.omit))),
    ref_imp_int_d = map(data, safely(~ lme(fixed = leaf_colouring ~ T.B + T.D,
                                           random = ~1 | METEO_ID, data = ., method="ML", correlation = autoregression_simple, na.action = na.omit)))
  )
  
