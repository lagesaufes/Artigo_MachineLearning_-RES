# =====================================================================
# 05_arvore_estabilidade.R
# (a) Árvore final (Tree-3, treino 80%, priors balanceados, poda por CV 1-EP)
# (b) Estabilidade por bootstrap (500 reamostragens) da estrutura da árvore
# (c) IC bootstrap do desempenho no conjunto de teste (hold-out)
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
saida <- file.path(dir_an, "saidas"); options(width = 160, digits = 4)
sp <- readRDS(file.path(saida, "split.rds")); tr <- sp$tr; te <- sp$te; im <- sp$im
dat_all <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv")); dat <- dat_all[!is.na(dat_all$y), ]; dat <- imput_apply(dat, im)

# ---- (a) árvore final ------------------------------------------------------
ft <- fit_tree(tr, vars_set3, balanced = TRUE, rule = "1se", seed = 103)
full <- attr(ft, "full")
cat("== Árvore final (treino) ==  nsplit =", attr(ft, "nsplit_sel"), " cp =", attr(ft, "cp_sel"), "\n"); print(ft)
cat("\nImportância (rpart: soma de goodness primário + surrogate):\n"); print(round(ft$variable.importance, 2))
cat("\nVariáveis usadas:", paste(unique(as.character(ft$frame$var[ft$frame$var != "<leaf>"])), collapse = ", "), "\n")
# contagens por nó terminal
fr <- ft$frame; term <- which(fr$var == "<leaf>")
leaves <- data.frame(node = as.integer(rownames(fr))[term], n = fr$n[term], n_NOT = fr$yval2[term, 2], n_YES = fr$yval2[term, 3])
leaves$pct_YES <- 100 * leaves$n_YES / leaves$n
leaves[, c("lo", "hi")] <- 100 * t(mapply(function(x, n) wilson(x, n), leaves$n_YES, leaves$n))
cat("\n== Nós terminais (treino) ==\n"); print(round(leaves, 1))
# regras
cat("\n== Regras ==\n"); print(rpart.plot::rpart.rules(ft, cover = TRUE, nn = TRUE, style = "tall"))
# avaliação no TESTE (mesmos nós)
pte <- round(predict(ft, te, type = "prob")[, "YES"], 6); lp <- round(fr$yval2[term, 5], 6)
te$node <- leaves$node[match(pte, lp)]
tn <- te %>% group_by(node) %>% summarise(n_test = n(), YES_test = sum(y == "YES"), .groups = "drop"); print(as.data.frame(tn))
saveRDS(list(ft = ft, leaves = leaves), file.path(saida, "arvore_final.rds"))

# árvore equivalente ajustada na amostra completa (descritiva; suplemento)
ft_all <- fit_tree(dat, vars_set3, balanced = TRUE, rule = "1se", seed = 203)
cat("\n== Árvore (amostra completa n=1510; descritiva) == nsplit =", attr(ft_all, "nsplit_sel"), "\n"); print(ft_all)
saveRDS(ft_all, file.path(saida, "arvore_amostra_completa.rds"))

# ---- (b) estabilidade por bootstrap ------------------------------------------
B <- 500; set.seed(777)
root_var <- character(B); nsp <- integer(B); used <- vector("list", B); root_ok <- logical(B)
for (b in 1:B) {
  ib <- sample(nrow(dat), replace = TRUE); db <- dat[ib, ]
  fb <- fit_tree(db, vars_set3, balanced = TRUE, rule = "1se", seed = 5000 + b)
  nsp[b] <- attr(fb, "nsplit_sel")
  v <- as.character(fb$frame$var[fb$frame$var != "<leaf>"])
  used[[b]] <- unique(v); root_var[b] <- if (length(v)) v[1] else "(root only)"
}
cat("\n== Estabilidade (", B, "bootstraps) ==\n", sep = "")
cat("Distribuição de nº de divisões (1-EP):\n"); print(table(nsp)); cat("Mediana:", median(nsp), "\n")
cat("Variável na raiz:\n"); print(round(sort(table(root_var), decreasing = TRUE) / B * 100, 1))
uv <- table(unlist(used)); uvdf <- data.frame(variavel = names(uv), pct_boot = round(100 * as.numeric(uv) / B, 1)) %>% arrange(desc(pct_boot))
cat("% de bootstraps em que a variável aparece em ao menos uma divisão:\n"); print(head(uvdf, 15))
write.csv(uvdf, file.path(saida, "estabilidade_arvore_variaveis.csv"), row.names = FALSE)
write.csv(data.frame(raiz = names(table(root_var)), pct = as.numeric(table(root_var)) / B * 100), file.path(saida, "estabilidade_arvore_raiz.csv"), row.names = FALSE)

# ---- (c) IC bootstrap no teste -------------------------------------------------
hp <- readRDS(file.path(saida, "holdout_preds.rds")); preds <- hp$preds; y01 <- hp$y01
set.seed(4242); Bt <- 2000; nms <- names(preds)
sel <- nms
boot_ci <- do.call(rbind, lapply(sel, function(m) {
  p <- preds[[m]]
  bm <- t(replicate(Bt, { i <- sample(length(y01), replace = TRUE); if (sum(y01[i]) == 0) rep(NA, 4) else {
    mm <- metricas(y01[i], p[i]); c(mm["AUC"], mm["PR_AUC"], mm["Balanced_accuracy"], mm["Sensitivity"]) } }))
  qs <- apply(bm, 2, quantile, probs = c(.025, .975), na.rm = TRUE)
  est <- metricas(y01, p)
  data.frame(modelo = m, AUC = est["AUC"], AUC_lo = qs[1, 1], AUC_hi = qs[2, 1], PR_AUC = est["PR_AUC"], PR_lo = qs[1, 2], PR_hi = qs[2, 2],
             BA = est["Balanced_accuracy"], BA_lo = qs[1, 3], BA_hi = qs[2, 3], row.names = NULL)
}))
print(boot_ci %>% mutate(across(where(is.numeric), ~round(.x, 3))))
write.csv(boot_ci, file.path(saida, "holdout_ic_bootstrap.csv"), row.names = FALSE)
cat("Prevalência no teste:", mean(y01), " | positivos:", sum(y01), "de", length(y01), "\n")
