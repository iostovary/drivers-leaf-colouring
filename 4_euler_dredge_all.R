### Setup ###

location <- "large_models/04_chapter_2" # use this location for computing cluster
#location <- paste0(getwd()) # us this location for local processing

data_subset <- "unscaled_"

library(nlme)
library(MuMIn) #automated model selection
library(data.table)
library(tidyverse)
library(cAIC4)

source(paste0(location, "00_helpers/rename_fun.R"))

random_simple <- readRDS(paste0(location, "/01_own_data/random_simple.rds"))

autoregression_simple <- readRDS(paste0(location, "/01_own_data/autoregression_simple.rds"))

fun_get_caic <- function(x) {
  tryCatch({
    cAIC(x)$caic # Accessing the specific value from the cAIC function
  }, error = function(e) {
    NA # Return NA or some indication of failure for models that cause an error
  })
}

# create array ####
if (!(Sys.getenv("SLURM_ARRAY_TASK_ID") == "")) {
  i <- as.numeric(Sys.getenv("SLURM_ARRAY_TASK_ID"))
}

table <- expand.grid(
  species = c("FS", "LD", "TC"),
  phase = "leaf_colouring",
  model = c("a", "b", "c", "d", "e"),
  stringsAsFactors = FALSE) %>%
  mutate(ID = row_number()) %>%
  relocate(ID)

species_ID <- table[i, "species"]
print(species_ID)
phase_ID <- table[i, "phase"]
print(phase_ID)
model_ID <- table[i, "model"]
print(model_ID)

# load species specific data ####
data <- readRDS(paste0(location, "/01_own_data/data_", data_subset , species_ID, "_", phase_ID, ".rds")) %>%
  rename_fun() %>%
  mutate(METEO_ID = factor(METEO_ID),
         RELIEF = factor(RELIEF),
         SOCIAL_SITUATION = factor(SOCIAL_SITUATION),
         EDGE_DIST_IMPUTED = factor(EDGE_DIST_IMPUTED)) # somehow cAIC is really bad with handling factors and it's best to make them explicit, even if R has recognized them correctly when reading the data set

# load fixed effects, because MumIn cannot find them otherwise
fixed_a <- readRDS(paste0(location, "/01_own_data/",
                          "fixed_a_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))
fixed_b <- readRDS(paste0(location, "/01_own_data/",
                          "fixed_b_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))
fixed_c <- readRDS(paste0(location, "/01_own_data/",
                          "fixed_c_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))
fixed_d <- readRDS(paste0(location, "/01_own_data/",
                          "fixed_d_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))
fixed_e <- readRDS(paste0(location, "/01_own_data/",
                          "fixed_e_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))

model <- readRDS(paste0(location, "/01_own_data/global_", model_ID, "_", species_ID, "_", phase_ID, ".rds"))

# create subset expression to limit models to always include at least one temperature term
# if omitted models without any temperature are considered for the evaluation, despite temperature being an established key driver of leaf colouring
# extract all terms from global model
terms_global <- names(coef(model)) %>% setdiff("(Intercept)")
# extract temperature terms
terms_T <- terms_global %>% stringr::str_subset("^T\\.")
# create and parse subset expressions
subset_expr <-
  if (length(terms_T) >= 2) {
    # if there are two temperature terms, create the subset (T1 | T2) && (T1 + T2)
    parse(text = paste0(
      terms_T[1], " | ", terms_T[2],
      " && ",
      terms_T[1], " + ", terms_T[2]
    ))[[1]]
  } else {
    # if there is only one temperature term, create the subset (T1)
    parse(text = paste0(terms_T[1]))
  }

# dredge ####
dredge_result <- dredge(model, extra = list("RMSE" = function(x) {sqrt(mean(residuals(x)^2))}),
                        rank = list(cAIC = fun_get_caic),
                        m.lim = c(1, 10),
                        subset = subset_expr)

# remove failed models from the results
dredge_result_clean <- subset(dredge_result, subset = !is.na(cAIC))
Weights(dredge_result_clean$cAIC)

# subset d 4 and recalculate weights
dredge_result_d4 <- subset(dredge_result_clean, subset = delta < 4)
Weights(dredge_result_d4$cAIC)

# subset d2 and recalculate weights
dredge_result_d2 <- subset(dredge_result_clean, subset = delta < 2)
Weights(dredge_result_d2$cAIC)

#rm(dredge_result)
#rm(dredge_result_clean)

# get most parsimonious models
parsimonious_d4 <- get.models(dredge_result_d4, subset = order(dredge_result_d4$df)[1:3], method = "ML")
parsimonious_d2 <- get.models(dredge_result_d2, subset = order(dredge_result_d2$df)[1:3], method = "ML")

# extract weights
summary_weight_all <- sw(dredge_result_clean) %>% as.data.frame() %>% rownames_to_column("PARAMETER") %>% rename(WEIGHT = 2) %>% mutate(MODEL = model_ID,
                                                                                                                                        WEIGHT = as.numeric(WEIGHT))

#summary_weight_d4 <- sw(dredge_result_d4) %>% as.data.frame() %>% rownames_to_column("PARAMETER") %>% rename(WEIGHT=2) %>% mutate(MODEL= model_ID)
summary_weight_d4 <- if (nrow(dredge_result_d4) <= 1) {tibble(PARAMETER = character(), WEIGHT = numeric(), MODEL = model_ID)
  } else {
    sw(dredge_result_d4) %>% as.data.frame() %>% rownames_to_column("PARAMETER") %>% rename(WEIGHT = 2) %>% mutate(MODEL = model_ID,
                                                                                                                   WEIGHT = as.numeric(WEIGHT))
  }

#summary_weight_d2 <- sw(dredge_result_d2) %>% as.data.frame() %>% rownames_to_column("PARAMETER") %>% rename(WEIGHT=2) %>% mutate(MODEL= model_ID)
summary_weight_d2 <- if (nrow(dredge_result_d2) <= 1) {tibble(PARAMETER = character(), WEIGHT = numeric(), MODEL = model_ID)
} else {
  sw(dredge_result_d2) %>% as.data.frame() %>% rownames_to_column("PARAMETER") %>% rename(WEIGHT = 2) %>% mutate(MODEL = model_ID,
                                                                                                                WEIGHT = as.numeric(WEIGHT))
}

best <- get.models(dredge_result_d2, subset = order(cAIC)[1:3], method = "ML") %>% setNames(paste0("best_", model_ID, "_", seq_along(.)))
saveRDS(best, paste0(location, "/01_own_data/output_data/",
                     "best_", model_ID, "_", species_ID, "_", gsub(" ", "_", phase_ID), ".rds"))

# save result ####
saveRDS(list(
  model_name = model_ID,
  dredge_result = dredge_result,
  dredge_result_d4 = dredge_result_d4,
  dredge_result_d2 = dredge_result_d2,
  parsimonious_d4 = parsimonious_d4,
  parsimonious_d2 = parsimonious_d2,
  summary_weight_all = summary_weight_all,
  summary_weight_d4 = summary_weight_d4,
  summary_weight_d2 = summary_weight_d2
),
paste0(location, "/01_own_data/output_data/",
       "dredge_", model_ID, "_", species_ID, "_", phase_ID, ".rds"))
