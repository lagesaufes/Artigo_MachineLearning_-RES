# =====================================================================
# 08_sensibilidade_limiar.R - sensibilidade da definição do desfecho (IN005)
# Primário: IN005 >= 100 (receita de taxas/tarifas >= despesa da prefeitura com RSU)
# Alternativas: IN005 > 100 (exclui igualdade exata), IN005 >= 75 (equilíbrio financeiro do PLANARES)
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R")); options(width = 160, digits = 3)
saida <- file.path(dir_an, "saidas")
d0 <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv")); d0 <- d0[!is.na(d0$in005), ]; rownames(d0) <- NULL
cat("IN005 exatamente 100.00:", sum(d0$in005 == 100), "| entre 99.99 e 100.01:", sum(abs(d0$in005 - 100) < 0.01), "| > 100:", sum(d0$in005 > 100), "| >= 75:", sum(d0$in005 >= 75), "| >= 50:", sum(d0$in005 >= 50), "\n")
defs <- list(`IN005 >= 100% (primary)` = function(x) x >= 100, `IN005 > 100% (strict)` = function(x) x > 100, `IN005 >= 75% (PLANARES balance)` = function(x) x >= 75)
d0$msc2 <- factor(ifelse(d0$msc %in% c("Fee on water bill", "Tariff"), "Water bill/tariff", "IPTU/separate bill"), levels = c("IPTU/separate bill", "Water bill/tariff"))
d0$mgmt2 <- factor(ifelse(d0$resp_mang == "Direct public administration", "Direct", "Autarchy/company"), levels = c("Direct", "Autarchy/company"))
R <- 5; K <- 5; out <- list()
for (nm in names(defs)) {
  d <- d0; d$y <- factor(ifelse(defs[[nm]](d$in005), "YES", "NOT"), levels = c("NOT", "YES")); y01 <- as.integer(d$y == "YES")
  aucs <- numeric(R); aucs_lr <- numeric(R); prs <- numeric(R)
  for (r in 1:R) {
    fo <- strat_folds(d$y, K, 2000 + r); p <- p2 <- numeric(nrow(d))
    for (k in 1:K) {
      tr <- d[fo != k, ]; te <- d[fo == k, ]; im <- imput_fit(tr, vars_set3); tr <- imput_apply(tr, im); te <- imput_apply(te, im)
      p[fo == k] <- pred_rf(fit_rf(tr, vars_set3, TRUE, FALSE, seed = 77 * r + k), te)
      g <- glm(y ~ msc2 + mgmt2 + wgc + pop_size_range, data = tr, family = binomial()); p2[fo == k] <- predict(g, te, type = "response")
    }
    aucs[r] <- auc_fast(y01, p); prs[r] <- prauc(y01, p); aucs_lr[r] <- auc_fast(y01, p2)
  }
  g <- glm(y ~ msc2 + mgmt2 + wgc + pop_size_range, data = d, family = binomial())
  ci <- suppressMessages(confint(g)); orr <- exp(cbind(coef(g), ci))[c("msc2Water bill/tariff", "mgmt2Autarchy/company", "wgc", "pop_size_range"), ]
  tb <- function(v) { t <- table(d[[v]], d$y); round(100 * t[, "YES"] / rowSums(t), 1) }
  out[[nm]] <- list(n_yes = sum(y01), prev = mean(y01), auc_rf = mean(aucs), auc_rf_sd = sd(aucs), prauc_rf = mean(prs), auc_lr = mean(aucs_lr), orr = orr, pct_msc = tb("msc2"), pct_mgmt = tb("mgmt2"))
  cat("\n=====", nm, "=====\nYES:", sum(y01), sprintf("(%.1f%%)", 100 * mean(y01)), "| RF balanced CV-AUC:", round(mean(aucs), 3), "+/-", round(sd(aucs), 3), "| PR-AUC:", round(mean(prs), 3), "| logistic CV-AUC:", round(mean(aucs_lr), 3), "\n")
  cat("% YES by mechanism:"); print(tb("msc2")); cat("% YES by management:"); print(tb("mgmt2")); cat("Adjusted OR (95% CI):\n"); print(round(orr, 2))
}
res <- do.call(rbind, lapply(names(out), function(nm) { o <- out[[nm]]; data.frame(definition = nm, n_yes = o$n_yes, prevalence = o$prev, AUC_RF_CV = o$auc_rf, AUC_RF_sd = o$auc_rf_sd, PRAUC_RF_CV = o$prauc_rf, AUC_logistic_CV = o$auc_lr,
  OR_water_bill = o$orr[1, 1], OR_wb_lo = o$orr[1, 2], OR_wb_hi = o$orr[1, 3], OR_autarchy_company = o$orr[2, 1], OR_ac_lo = o$orr[2, 2], OR_ac_hi = o$orr[2, 3], OR_wgc = o$orr[3, 1], OR_wgc_lo = o$orr[3, 2], OR_wgc_hi = o$orr[3, 3],
  OR_size_per_band = o$orr[4, 1], OR_sz_lo = o$orr[4, 2], OR_sz_hi = o$orr[4, 3]) }))
write.csv(res, file.path(saida, "sensibilidade_limiar.csv"), row.names = FALSE); print(t(round(res[, -1], 3)))
