
library(dplyr)
library(synthpop)

setwd("C:\\Users\\Sofia Partilora\\OneDrive\\Desktop")
raw_data <- readxl::read_xlsx('strategy_wide_solo_event.xlsx')
raw_data <- raw_data[raw_data$record_id >= 68, ] # per ora rimaniamo fino al 68

# MMSE resa numerica
raw_data$totale_mmse_t0_arm_1 <- as.numeric(raw_data$totale_mmse_t0_arm_1)
raw_data$totale_mmse_t1_dimissione_56_arm_1 <- as.numeric(raw_data$totale_mmse_t1_dimissione_56_arm_1)
raw_data$totale_mmse_t1_dimissione_ex_2_arm_1 <- as.numeric(raw_data$totale_mmse_t1_dimissione_ex_2_arm_1)

# prendo sindromi lacunari come reference 
raw_data$ictus_ischemico_circ_post_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 2, 1, 0)
raw_data$ictus_ischemico_compl_circ_ant_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 3, 1, 0)
raw_data$ictus_ischemico_parz_circ_ant_t0 <- ifelse(raw_data$tipologia_ictus_ischemico_2_t0_arm_1 == 4, 1, 0)

# nessun lato come reference
raw_data$lato_lesione_destro_t0  <- ifelse(raw_data$lato_t0_arm_1 == 1, 1, 0)
raw_data$lato_lesione_sinistro_t0 <- ifelse(raw_data$lato_t0_arm_1 == 2, 1, 0)
raw_data$lato_lesione_bilaterale_t0 <- ifelse(raw_data$lato_t0_arm_1 == 3, 1, 0)

# coalesce prende il primo valore non NA tra le variabili, quindi guarda prima se ho un valore al 
# codice 26 e poi sennò prende quello con codice 56

raw_data <- raw_data %>%
  mutate(
    
    mbi_t1   = coalesce(totale_mbi_t1_dimissione_ex_2_arm_1,   totale_mbi_t1_dimissione_56_arm_1),
    
    tct_t1   = coalesce(totale_tct_t1_dimissione_ex_2_arm_1,   totale_tct_t1_dimissione_56_arm_1),
    
    mmse_t1  = coalesce(totale_mmse_t1_dimissione_ex_2_arm_1,  totale_mmse_t1_dimissione_56_arm_1),
    
    fac_t1   = coalesce(fac_t1_dimissione_ex_2_arm_1,          fac_t1_dimissione_56_arm_1),
    
    sppb_t1  = coalesce(totale_sppb_t1_dimissione_ex_2_arm_1,  totale_sppb_t1_dimissione_56_arm_1),
    
    mrs_t1   = coalesce(mrs_t1_dimissione_ex_2_arm_1,          mrs_t1_dimissione_56_arm_1),
    
    scala_instabilita_clinica_1_t1 = coalesce(scala_instabilit_clinica___1_t1_dimissione_ex_2_arm_1,
                                              scala_instabilit_clinica___1_t1_dimissione_56_arm_1),
    
    scala_instabilita_clinica_2_t1 = coalesce(scala_instabilit_clinica___2_t1_dimissione_ex_2_arm_1,
                                              scala_instabilit_clinica___2_t1_dimissione_56_arm_1),
    
    dimissione_presso_t1 = coalesce(dimissione_presso_t1_dimissione_ex_2_arm_1,
                                    dimissione_presso_t1_dimissione_56_arm_1)
    
  )


# codebook summary of the variables
codebook.syn(raw_data)$tab 

# ripuliamo le variabili che non ci interessano più:
var_to_omit <- c( 'scala_instabilit_clinica___1_t1_dimissione_ex_2_arm_1','scala_instabilit_clinica___1_t1_dimissione_56_arm_1',
                  'scala_instabilit_clinica___2_t1_dimissione_ex_2_arm_1', 'scala_instabilit_clinica___2_t1_dimissione_56_arm_1',
                  'totale_mbi_t1_dimissione_ex_2_arm_1', 'totale_mbi_t1_dimissione_56_arm_1',
                  'mrs_t1_dimissione_ex_2_arm_1', 'mrs_t1_dimissione_56_arm_1',
                  'fac_t1_dimissione_ex_2_arm_1', 'fac_t1_dimissione_56_arm_1',
                  'totale_sppb_t1_dimissione_ex_2_arm_1', 'totale_sppb_t1_dimissione_56_arm_1',
                  'totale_mmse_t1_dimissione_ex_2_arm_1', 'totale_mmse_t1_dimissione_56_arm_1',
                  'lato_t0_arm_1', 'tipologia_ictus_ischemico_2_t0_arm_1'
)


# tolgo tutte le variabili non utili + elimino osservazioni con arrivo <0 o >40
clean_data <- raw_data %>%
  select(-all_of(var_to_omit)) %>%
  filter(is.na(arr_evento_t0_arm_1) | 
           (arr_evento_t0_arm_1 >= 0 & arr_evento_t0_arm_1 <= 40))


n_na <- raw_data %>%
  select(-all_of(var_to_omit)) %>%
  filter(is.na(arr_evento_t0_arm_1)) %>%
  nrow()
n_out_of_range <- raw_data %>%
  select(-all_of(var_to_omit)) %>%
  filter(!is.na(arr_evento_t0_arm_1),
         arr_evento_t0_arm_1 < 0 | arr_evento_t0_arm_1 > 40) %>%
  nrow()

clean_data <- raw_data %>%
  select(-all_of(var_to_omit)) %>%
  filter(is.na(arr_evento_t0_arm_1) |
           (arr_evento_t0_arm_1 >= 0 & arr_evento_t0_arm_1 <= 40))

n_na
#326
n_out_of_range
#48



# Elimino soggetti senza mBI alla dimissione (outcome mancante)
#n_missingoutcome <- raw_data %>%
#  select(-all_of(var_to_omit)) %>%
#  filter(is.na(mbi_t1)) %>%
#  nrow()

#n_missingoutcome
#360


# imputo valori:
id_imp <- c(85, 187, 378, 402, 411, 414, 422, 430, 444, 459, 489)
mbi_imp <- c(87, 91, 67, 67, 85, 100, 43, 95, 100, 98, 100)

for (i in seq_along(id_imp)){
  
  clean_data$mbi_t1[clean_data$record_id == id_imp[i]] <- mbi_imp[i]
  
}


# DATASET PULITO
write.csv(clean_data, "clean_dataset.csv")


nrow(raw_data)
#750
#######################################à


# libraries:
library(tidyverse)
library(caret)
library(synthpop)
library(recipes)


set.seed(2026)


# import dataset
original <- read_csv('clean_dataset.csv')[,-1]

nrow(original)
#702

# ------------------ #
# HOLD-OUT SPLITTING #
# ------------------ #
dir.create('hold_out', showWarnings = F)

split_random <- function(df, p = 0.70, seed = 1) {
  set.seed(seed)
  n <- nrow(df)
  idx <- sample(seq_len(n), size = floor(p * n))
  list(
    train = df[idx, ],
    test  = df[-idx, ]
  )
}


split <- split_random(original, p = .8, seed = 2026)

develop <- split$train
test <- split$test

write.csv(develop, "hold_out/development.csv")
write.csv(test, "hold_out/test.csv")


# ------------------ #
#  CROSS VALIDATION  #
# ------------------ #


folds <- createFolds(rownames(develop), k = 5, list = T, returnTrain = F)

dir.create('folds_csv', showWarnings = F)

folds_spl <- lapply(folds,
                    function(x){
                      validation <- develop[x,]
                      train <- develop[-x,]
                      list(train = train, validation = validation) 
                    }
)

for (i in seq_along(folds_spl)) {
  write.csv(folds_spl[[i]]$train,      paste0("folds_csv/train_fold", i, ".csv"), row.names = F)
  write.csv(folds_spl[[i]]$validation, paste0("folds_csv/val_fold",   i, ".csv"), row.names = F)
}


# ------------------ #
#     IMPUTATION     #
# ------------------ #


dir.create('folds_imputed', showWarnings = F)

k = 5 # neighbours to include, between 5-10

for (i in seq_along(folds_spl)){
  
  fold_train <- folds_spl[[i]]$train
  fold_val <- folds_spl[[i]]$validation
  
  rec <- recipe(~., data=fold_train) %>%
    step_impute_knn(everything(), neighbors = k) %>%
    prep(training = fold_train)
  
  
  train_imp <- bake(rec, new_data=NULL)
  val_imp <- bake(rec, new_data = fold_val)
  
  write.csv(train_imp, paste0("folds_imputed/train_fold", i, ".csv"), row.names = F)
  write.csv(val_imp,   paste0("folds_imputed/val_fold",   i, ".csv"), row.names = F)
  
}

## Imputing development and test set

dir.create('hold_out_imputed', showWarnings = F)

rec_dev <- recipe(~., data=develop) %>%
  step_impute_knn(everything(), neighbors = k) %>%
  prep(training = develop)

dev_imp <- bake(rec_dev, new_data=NULL)
test_imp <- bake(rec_dev, new_data = test)

write.csv(dev_imp, paste0("hold_out_imputed/development.csv"), row.names = F)
write.csv(test_imp,   paste0("hold_out_imputed/test.csv"), row.names = F)


# ------------------ #
#     SYNTHETIZE     #
# ------------------ #

dir.create('folds_synthetic', showWarnings = F)

for ( i in seq_along(folds_spl)) {
  
  train_imp <- read_csv(paste0("folds_imputed/train_fold", i, ".csv"))[,-1] 
  
  n_real <- nrow(train_imp)
  n_synth <- 2000 - n_real
  
  synth <- syn(train_imp, k= n_synth, seed=2026)
  
  train_augmented <- rbind(train_imp, synth$syn)
  
  write.csv(train_augmented, paste0("folds_synthetic/train_syn_fold", i, ".csv"), row.names = F)
  
  cat("Fold", i, "- real:", n_real, "| synthetic:", n_synth, 
      "| totale:", nrow(train_augmented), "\n")
  
}


## synthetize also development
dir.create("development_synthetic", showWarnings = F)

dev_imp <- read_csv("hold_out_imputed/development.csv")[,-1]

n_real <- nrow(dev_imp)
n_synth <- 2000 - n_real

synth <- syn(dev_imp, k= n_synth, seed=2026)

dev_augmented <- rbind(dev_imp, synth$syn)
write.csv(dev_augmented, "development_synthetic/development_syn.csv", row.names = F)

cat("Development:", n_real, "| synthetic:", n_synth, "| totale:", nrow(dev_augmented), "\n")


# ======================================================= #
#              CARICAMENTO FOLD PER TUNING                #
# ======================================================= #


# train: fold sintetici | validation: fold imputati
load_folds <- function(n = 5) {
  lapply(1:n, function(i) {
    train <- read_csv(paste0("folds_synthetic/train_syn_fold", i, ".csv"), show_col_types = FALSE)
    val   <- read_csv(paste0("folds_imputed/val_fold",         i, ".csv"), show_col_types = FALSE)
    list(train = train, val = val)
  })
}

folds_data <- load_folds()


develop <- read_csv("hold_out_imputed/development.csv")
test <- read_csv("hold_out_imputed/test.csv")

outcome <- "mbi_t1"

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}



# ======================================================= #
#         FUNZIONE GENERICA DI GRID SEARCH                #
# ======================================================= #

# per ogni riga della griglia:
#   1. addestra il modello sui 5 fold sintetici
#   2. valida sui rispettivi 5 fold imputati
#   3. calcola i 5 RMSE e ne fa la media
# restituisce il dataframe ordinato per mean_rmse crescente



library(e1071)
library(rpart)
library(ranger)
library(xgboost)
library(tidyverse)

#cuore del tuning: per ogni riga della griglia di iperparametri prende una combinazione 
#di iperparametri, addestra il modello sui 5 fold di training sintetici, lo valida sui 5 fold di validation imputati
#calcola i 5 RMSE e ne fa la media e la deviazione standard, salva il risultato


run_grid <- function(param_grid, fit_fn, predict_fn,
                     folds = folds_data, out = outcome) {
  
  results <- vector("list", nrow(param_grid))
  
  for (g in seq_len(nrow(param_grid))) {
    
    params     <- param_grid[g, , drop = FALSE]
    fold_rmses <- numeric(length(folds))
    
    for (i in seq_along(folds)) {
      train <- folds[[i]]$train
      val   <- folds[[i]]$val
      model <- fit_fn(params, train, out)
      pred  <- predict_fn(model, val, out)
      fold_rmses[i] <- rmse(val[[out]], pred)
    }
    
    results[[g]] <- cbind(params,
                          mean_rmse = mean(fold_rmses),
                          sd_rmse   = sd(fold_rmses))
    
    cat(sprintf("Grid %d/%d | mean RMSE = %.4f\n",
                g, nrow(param_grid), mean(fold_rmses)))
  }
  
  bind_rows(results) %>% arrange(mean_rmse)
}


#Per ognuno dei 4 algoritmi facciamo: 
#_grid: per definire la griglia degli iperparametri (expand.grid crea automaticamente tutte le combinazioni di iperparametri)
#_fit: per definire come fittare il modello
#_predict: per definire come predire
#run_grid prova tutte le combinazioni e le salva in un csv

# ======================================================= #
#                        SVM                              #
# ======================================================= #

svm_grid <- expand.grid(
  cost  = c(0.1, 1, 10, 100),
  gamma = c(0.001, 0.01, 0.1, 1)
)

svm_fit <- function(params, train, out) {
  svm(as.formula(paste(out, "~ .")), data = train,
      kernel = "radial",
      cost   = params$cost,
      gamma  = params$gamma)
}

svm_predict <- function(model, val, out) {
  as.numeric(predict(model, val))
}

cat("\n=== SVM ===\n")
svm_results <- run_grid(svm_grid, svm_fit, svm_predict)
write_csv(svm_results, "tuning_svm.csv")
cat("Migliore SVM:\n"); print(head(svm_results, 1))


# ======================================================= #
#                    DECISION TREE                        #
# ======================================================= #

dt_grid <- expand.grid(
  max_depth = c(3, 5, 7, 10),
  minsplit  = c(5, 10, 20),
  cp        = c(0.001, 0.01, 0.1)
)

dt_fit <- function(params, train, out) {
  rpart(as.formula(paste(out, "~ .")), data = train,
        control = rpart.control(
          maxdepth = params$max_depth,
          minsplit = params$minsplit,
          cp       = params$cp
        ))
}

dt_predict <- function(model, val, out) {
  as.numeric(predict(model, val))
}

cat("\n=== DECISION TREE ===\n")
dt_results <- run_grid(dt_grid, dt_fit, dt_predict)
write_csv(dt_results, "tuning_decision_tree.csv")
cat("Migliore Decision Tree:\n"); print(head(dt_results, 1))


# ======================================================= #
#                    RANDOM FOREST                        #
# ======================================================= #

rf_grid <- expand.grid(
  num.trees     = c(100, 300, 500),
  mtry          = c(5, 10, 20),
  min.node.size = c(1, 5, 10)
)

rf_fit <- function(params, train, out) {
  ranger(as.formula(paste(out, "~ .")), data = train,
         num.trees     = params$num.trees,
         mtry          = params$mtry,
         min.node.size = params$min.node.size,
         seed          = 2026)
}

rf_predict <- function(model, val, out) {
  predict(model, val)$predictions
}

cat("\n=== RANDOM FOREST ===\n")
rf_results <- run_grid(rf_grid, rf_fit, rf_predict)
write_csv(rf_results, "tuning_random_forest.csv")
cat("Migliore Random Forest:\n"); print(head(rf_results, 1))


# ======================================================= #
#                       XGBOOST                          #
# ======================================================= #

xgb_grid <- expand.grid(
  eta              = c(0.01, 0.1, 0.3),
  max_depth        = c(3, 5, 7),
  nrounds          = c(100, 300, 500),
  subsample        = c(0.7, 1.0),
  colsample_bytree = c(0.7, 1.0)
)

xgb_fit <- function(params, train, out) {
  xgboost(data             = as.matrix(train %>% select(-all_of(out))),
          label            = train[[out]],
          eta              = params$eta,
          max_depth        = params$max_depth,
          nrounds          = params$nrounds,
          subsample        = params$subsample,
          colsample_bytree = params$colsample_bytree,
          objective        = "reg:squarederror",
          verbose          = 0)
}

xgb_predict <- function(model, val, out) {
  predict(model, as.matrix(val %>% select(-all_of(out))))
}

cat("\n=== XGBOOST ===\n")
xgb_results <- run_grid(xgb_grid, xgb_fit, xgb_predict)
write_csv(xgb_results, "tuning_xgboost.csv")
cat("Migliore XGBoost:\n"); print(head(xgb_results, 1))



# ======================================================= #
#            RIEPILOGO MIGLIORI PER ALGORITMO             #
# ======================================================= #

#Prendiamo ora la migliore configurazione di ciascun algoritmo (riga 1 di ogni risultato già ordinato)
#e le mette in un'unica tabella
#Si seleziona poi il vincitore assoluto come il minimo tra i 4

#Creiamo una tabella con 4 righe, una per ciascun algoritmo. 
#Con mutate aggiungiamo una colonna nel dataframe chiamata "algorithm" con il valore "SVM", poi "Decision tree"...
#.before=1 dice dove posizionare la nuova colonna, che nel nostro caso vogliamo come prima
# %>% vuol dire "prendi il risultato di sinistra e passalo come input alla funzione di destra"

best_summary <- bind_rows(
  head(svm_results, 1) %>% mutate(algorithm = "SVM",           .before = 1),
  head(dt_results,  1) %>% mutate(algorithm = "Decision Tree", .before = 1),
  head(rf_results,  1) %>% mutate(algorithm = "Random Forest", .before = 1),
  head(xgb_results, 1) %>% mutate(algorithm = "XGBoost",       .before = 1)
)

write_csv(best_summary, "tuning_best_summary.csv")
cat("\n=== MIGLIORE CONFIGURAZIONE PER ALGORITMO ===\n")
print(best_summary)


# algoritmo vincitore = quello con mean_rmse minimo tra i 4
winner <- best_summary %>% slice_min(mean_rmse, n = 1)
cat(sprintf("\nAlgoritmo vincitore: %s (mean CV RMSE = %.4f)\n",
            winner$algorithm, winner$mean_rmse))


# ======================================================= #
#        FIT DEL VINCITORE SU UN TRAINING SET             #
# ======================================================= #

#Funzione generica che sa come addestrare qualsiasi dei 4 algoritmi
#Prende in input l'algoritmo migliore, i suoi iperparametri migliori, 
#un training set e un test set e restituisce il modello, 
#le predizioni e l'RMSE

fit_winner <- function(algorithm, params, train, test, out = outcome) {
  
  f      <- as.formula(paste(out, "~ ."))
  actual <- test[[out]]
  
  if (algorithm == "SVM") {
    model     <- svm(f, data = train, kernel = "radial",
                     cost  = params$cost,
                     gamma = params$gamma)
    predicted <- as.numeric(predict(model, test))
  } 
  else if (algorithm == "Decision Tree") {
    model     <- rpart(f, data = train,
                       control = rpart.control(
                         maxdepth = params$max_depth,
                         minsplit = params$minsplit,
                         cp       = params$cp))
    predicted <- as.numeric(predict(model, test))
    
  } 
  else if (algorithm == "Random Forest") {
    model     <- ranger(f, data = train,
                        num.trees     = params$num.trees,
                        mtry          = params$mtry,
                        min.node.size = params$min.node.size,
                        seed          = 2026)
    predicted <- predict(model, test)$predictions
  } 
  else if (algorithm == "XGBoost") {
    model     <- xgboost(
      data             = as.matrix(train %>% select(-all_of(out))),
      label            = train[[out]],
      eta              = params$eta,
      max_depth        = params$max_depth,
      nrounds          = params$nrounds,
      subsample        = params$subsample,
      colsample_bytree = params$colsample_bytree,
      objective        = "reg:squarederror",
      verbose          = 0)
    predicted <- predict(model, as.matrix(test %>% select(-all_of(out))))
  }
  list(model     = model,
       predicted = predicted,
       actual    = actual,
       rmse      = rmse(actual, predicted))
}


# ======================================================= #
#                   LEARNING CURVE                        #
# ======================================================= #

#Frazioni del development sintetico usate come training
#Il test set imputato è sempre fisso

dev_syn <- read_csv("development_synthetic/development_syn.csv", show_col_types = FALSE)
test_imp <- read_csv("hold_out_imputed/test.csv", show_col_types = FALSE)

#Definiamo le dimensioni campionarie da esplorare. Per ognuna ripetiamo il processo k_rep volte
sample_sizes <- c(1, seq(50, 200, by = 50), seq(300, 500, by = 100), seq(700, 2000, by = 200))
sample_sizes <- sample_sizes[sample_sizes <= nrow(dev_syn)]

k_rep        <- 50  # numero di ripetizioni per ogni dimensione campionaria
learning_curve <- vector("list", length(sample_sizes))

for (s_idx in seq_along(sample_sizes)) {
  
  n_sub      <- sample_sizes[s_idx]
  rmse_reps  <- numeric(k_rep)
  
  for (k_idx in 1:k_rep) {
    
    # ogni ripetizione usa un seed diverso ma riproducibile
    set.seed(2026 + k_idx)
    idx_sub <- sample(seq_len(nrow(dev_syn)), size = n_sub)
    dev_sub <- dev_syn[idx_sub, ]
    
    fit_sub <- fit_winner(
      algorithm = winner$algorithm,
      params    = winner,
      train     = dev_sub,
      test      = test_imp
    )
    
    rmse_reps[k_idx] <- fit_sub$rmse
  }
  learning_curve[[s_idx]] <- tibble(
    n_train    = n_sub,
    rmse_mean  = mean(rmse_reps),
    rmse_sd    = sd(rmse_reps),
    algorithm  = winner$algorithm
  )
  
  cat(sprintf("n_train = %4d | mean RMSE = %.4f | sd = %.4f\n",
              n_sub, mean(rmse_reps), sd(rmse_reps)))
}

learning_curve <- bind_rows(learning_curve)
write_csv(learning_curve, "learning_curve.csv")
    


# ======================================================= #
#                  PLOT LEARNING CURVE                    #
# ======================================================= #

#Costruiamo il grafico con tre layer sovrapposti: 
#ribbon: rappresenta +/- deviazione standard attorno alla media, più è larga e più i risultati sono variabili attorno alla media
#line: la curva principale 
#point + text: sono i singoli punti con il valore RMSE medio annotato 

ggplot(learning_curve, aes(x = n_train, y = rmse_mean)) +
  geom_ribbon(aes(ymin = rmse_mean - rmse_sd,
                  ymax = rmse_mean + rmse_sd),
              fill = "#2E6DA4", alpha = 0.15) +
  geom_line(colour = "#2E6DA4", linewidth = 1) +
  geom_point(colour = "#2E6DA4", size = 3) +
  geom_text(aes(label = sprintf("%.2f", rmse_mean)),
            vjust = -1, size = 3.2, colour = "grey30") +
  scale_x_continuous(breaks = learning_curve$n_train) +
  labs(
    title    = paste("Learning Curve –", winner$algorithm),
    subtitle = paste0("Media RMSE sul test set su ", k_rep,
                      " ripetizioni per ogni dimensione campionaria"),
    x        = "Dimensione del training set (n)",
    y        = "RMSE medio (test set)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", colour = "#1B3A5C"),
    plot.subtitle    = element_text(colour = "grey40"),
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 9)
  )


ggsave("learning_curve.png", width = 12, height = 6, dpi = 300)


