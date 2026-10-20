# =====================================================================
# 03_cv_repetida.R - Validação cruzada estratificada repetida (10 x 5 folds)
# Todos os passos (imputação, poda, balanceamento) dentro de cada fold de treino.
# Saídas: métricas por modelo, previsões OOF, importância por permutação (ΔAUC).
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
saida <- file.path(dir_an, "saidas"); options(width = 150, digits = 4)
R <- 10; K <- 5
dat_all <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv")); dat <- dat_all[!is.na(dat_all$y), ]; rownames(dat) <- NULL
y01 <- as.integer(dat$y == "YES"); n <- nrow(dat)

# conjuntos "estrutural" x "acionável"
vars_struct <- c("pop_size_range", "regiao")
vars_action <- setdiff(vars_set3, "pop_size_range")
vars_all_ctx <- c(vars_set3, "regiao")
imp_vars <- unique(c(vars_set3, "regiao"))
dat$regiao <- factor(dat$regiao)

# glm de referência com as variáveis-chave (para calibrar expectativas)
dat$msc3 <- factor(ifelse(dat$msc %in% c("Fee on water bill", "Tariff"), "Water bill/tariff", as.character(dat$msc)))
dat$mgmt3 <- factor(ifelse(dat$resp_mang == "Direct public administration", "Direct public administration",
                    ifelse(dat$resp_mang == "Autarchy (autonomous agency)", "Autarchy", "Public/mixed company")))

modelos <- c("Baseline (majority class)",
             "Tree-1 (balanced)", "Tree-2 (balanced)", "Tree-3 (balanced)", "Tree-3 (unweighted)",
             "Bagging (balanced)", "Random forest (standard)", "Random forest (balanced)",
             "RF balanced: structural only", "RF balanced: actionable only", "RF balanced: all + region",
             "Logistic (msc3+mgmt3+wgc+size)")
oof <- array(NA_real_, dim = c(n, length(modelos), R), dimnames = list(NULL, modelos, NULL))
nsplit_log <- list()

# importância por permutação (ΔAUC no fold de teste) - RF balanceada, conjunto completo
grp_map <- split(grupos$nome, grupos$grupo); grp_map <- grp_map[names(grp_map) != "(excluded: constant)"]
imp_var <- list(); imp_grp <- list()

perm_importance <- function(mod, te, vars, grp_map, base_auc, B = 5, seed = 1) {
  set.seed(seed)
  iv <- sapply(vars, function(v) mean(replicate(B, { t2 <- te; t2[[v]] <- sample(t2[[v]]); base_auc - auc_fast(as.integer(te$y == "YES"), pred_rf(mod, t2)) })))
  ig <- sapply(grp_map, function(vs) mean(replicate(B, { t2 <- te; ix <- sample(nrow(te)); for (v in vs) t2[[v]] <- te[[v]][ix]; base_auc - auc_fast(as.integer(te$y == "YES"), pred_rf(mod, t2)) })))
  list(var = iv, grp = ig)
}

t0 <- Sys.time()
for (r in 1:R) {
  folds <- strat_folds(dat$y, K = K, seed = 1000 + r)
  for (k in 1:K) {
    tr <- dat[folds != k, ]; te <- dat[folds == k, ]; idx <- which(folds == k)
    im <- imput_fit(tr, imp_vars); tr <- imput_apply(tr, im); te <- imput_apply(te, im)
    sd0 <- 10000 * r + k
    oof[idx, "Baseline (majority class)", r] <- 0
    for (s in 1:3) oof[idx, paste0("Tree-", s, " (balanced)"), r] <- pred_tree(fit_tree(tr, get(paste0("vars_set", s)), TRUE, rule = "1se", seed = sd0 + s), te)
    ftu <- fit_tree(tr, vars_set3, FALSE, rule = "1se", seed = sd0 + 4)
    oof[idx, "Tree-3 (unweighted)", r] <- pred_tree(ftu, te)
    nsplit_log[[length(nsplit_log) + 1]] <- data.frame(r = r, k = k, nsplit_unweighted = attr(ftu, "nsplit_sel"))
    oof[idx, "Bagging (balanced)", r] <- pred_rf(fit_rf(tr, vars_set3, TRUE, TRUE, seed = sd0 + 5), te)
    oof[idx, "Random forest (standard)", r] <- pred_rf(fit_rf(tr, vars_set3, FALSE, FALSE, seed = sd0 + 6), te)
    m_rfb <- fit_rf(tr, vars_set3, TRUE, FALSE, seed = sd0 + 7)
    pb <- pred_rf(m_rfb, te); oof[idx, "Random forest (balanced)", r] <- pb
    oof[idx, "RF balanced: structural only", r] <- pred_rf(fit_rf(tr, vars_struct, TRUE, FALSE, mtry = 1, seed = sd0 + 8), te)
    oof[idx, "RF balanced: actionable only", r] <- pred_rf(fit_rf(tr, vars_action, TRUE, FALSE, seed = sd0 + 9), te)
    oof[idx, "RF balanced: all + region", r] <- pred_rf(fit_rf(tr, vars_all_ctx, TRUE, FALSE, seed = sd0 + 10), te)
    g <- glm(y ~ msc3 + mgmt3 + wgc + pop_size_range, data = tr, family = binomial())
    oof[idx, "Logistic (msc3+mgmt3+wgc+size)", r] <- predict(g, te, type = "response")
    if (r <= 5) {   # importância: 5 repetições x 5 folds = 25 folds
      pi <- perm_importance(m_rfb, te, vars_set3, grp_map, auc_fast(as.integer(te$y == "YES"), pb), B = 5, seed = sd0)
      imp_var[[length(imp_var) + 1]] <- data.frame(r = r, k = k, variable = names(pi$var), d_auc = as.numeric(pi$var))
      imp_grp[[length(imp_grp) + 1]] <- data.frame(r = r, k = k, group = names(pi$grp), d_auc = as.numeric(pi$grp))
    }
  }
  cat(sprintf("repetição %d/%d concluída (%.1f min)\n", r, R, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  flush.console()
}

# --- métricas por repetição (previsões OOF agrupadas) ---
met_rep <- do.call(rbind, lapply(modelos, function(m) {
  do.call(rbind, lapply(1:R, function(r) { p <- oof[, m, r]; data.frame(modelo = m, rep = r, t(metricas(y01, p, 0.5))) }))
}))
resumo <- met_rep %>% group_by(modelo) %>%
  summarise(across(c(AUC, PR_AUC, Accuracy, Balanced_accuracy, Sensitivity, Specificity, PPV, NPV, F1, Kappa, MCC),
                   list(mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE)), .names = "{.col}__{.fn}"),
            across(c(TP, FP, TN, FN), ~mean(.x), .names = "{.col}"), .groups = "drop")
resumo <- resumo[match(modelos, resumo$modelo), ]
print(as.data.frame(resumo %>% mutate(across(where(is.numeric), ~round(.x, 3)))))

# IC DeLong (repetição 1) para AUC
ci_auc <- do.call(rbind, lapply(modelos[-1], function(m) {
  p <- oof[, m, 1]; if (length(unique(p)) < 2) return(NULL)
  ci <- suppressMessages(ci.auc(roc(y01, p, quiet = TRUE), method = "delong"))
  data.frame(modelo = m, AUC_lo = ci[1], AUC_rep1 = ci[2], AUC_hi = ci[3])
}))
print(ci_auc)

imp_var_df <- do.call(rbind, imp_var); imp_grp_df <- do.call(rbind, imp_grp)
iv <- imp_var_df %>% group_by(variable) %>% summarise(mean_dAUC = mean(d_auc), sd = sd(d_auc), se = sd(d_auc) / sqrt(n()), .groups = "drop") %>% arrange(desc(mean_dAUC))
ig <- imp_grp_df %>% group_by(group) %>% summarise(mean_dAUC = mean(d_auc), sd = sd(d_auc), se = sd(d_auc) / sqrt(n()), .groups = "drop") %>% arrange(desc(mean_dAUC))
cat("\n== Importância por permutação: variáveis (top 15) ==\n"); print(head(as.data.frame(iv), 15))
cat("\n== Importância por permutação: grupos ==\n"); print(as.data.frame(ig))
cat("\nÁrvore sem ponderação: nº de divisões escolhidas (1-EP) nos", K * R, "folds:\n"); print(table(do.call(rbind, nsplit_log)$nsplit_unweighted))

write.csv(met_rep, file.path(saida, "cv_metricas_por_repeticao.csv"), row.names = FALSE)
write.csv(resumo, file.path(saida, "cv_resumo_metricas.csv"), row.names = FALSE)
write.csv(ci_auc, file.path(saida, "cv_auc_delong.csv"), row.names = FALSE)
write.csv(iv, file.path(saida, "cv_importancia_variaveis.csv"), row.names = FALSE)
write.csv(ig, file.path(saida, "cv_importancia_grupos.csv"), row.names = FALSE)
saveRDS(list(oof = oof, y01 = y01, dat = dat, folds_info = list(R = R, K = K)), file.path(saida, "cv_oof.rds"))
cat("\nTempo total:", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
