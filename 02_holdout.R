# =====================================================================
# 02_holdout.R - Descritivas, partição treino/teste e modelos (hold-out)
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
suppressPackageStartupMessages(library(rsample))
saida <- file.path(dir_an, "saidas"); fig <- file.path(dir_an, "figuras")
dir.create(saida, showWarnings = FALSE); dir.create(fig, showWarnings = FALSE)
options(width = 150, digits = 4)

dat_all <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv"))
cat("Municípios na base:", nrow(dat_all), "\n")
cat("IN005 ausente:", sum(is.na(dat_all$y)), "(codigo", dat_all$codigo[is.na(dat_all$y)], ")\n")
dat <- dat_all[!is.na(dat_all$y), ]
cat("Analisados:", nrow(dat), "\n"); print(table(dat$y)); print(round(100 * prop.table(table(dat$y)), 2))

# --- partição 80/20 estratificada (mesma semente do artigo original: set.seed(0)) ---
set.seed(0)
sp <- initial_split(dat, prop = 0.8, strata = y)
tr <- training(sp); te <- testing(sp)
cat("\nTreino:", nrow(tr), " (YES =", sum(tr$y == "YES"), ") | Teste:", nrow(te), " (YES =", sum(te$y == "YES"), ")\n")
im <- imput_fit(tr, vars_set3); tr <- imput_apply(tr, im); te <- imput_apply(te, im)
saveRDS(list(tr = tr, te = te, im = im), file.path(saida, "split.rds"))

y01 <- as.integer(te$y == "YES")
res <- list(); preds <- list()
add <- function(nm, p) { preds[[nm]] <<- p; res[[nm]] <<- metricas(y01, p) }

# baseline: classe majoritária (prevê sempre NOT) -> p constante = 0
add("Baseline (majority class)", rep(0, nrow(te)))

# árvores: sets 1-3, priors balanceados, poda 1-EP  e  versão "ingênua" (sem priors)
for (s in 1:3) {
  vs <- get(paste0("vars_set", s))
  ft <- fit_tree(tr, vs, balanced = TRUE, rule = "1se", seed = 100 + s)
  cat("\nTree-", s, " balanced, 1-SE: nsplit =", attr(ft, "nsplit_sel"), "cp =", attr(ft, "cp_sel"), "\n", sep = "")
  print(attr(ft, "full")$cptable)
  add(paste0("Tree-", s, " (balanced, CV-pruned 1-SE)"), pred_tree(ft, te))
  ft2 <- fit_tree(tr, vs, balanced = TRUE, rule = "min", seed = 100 + s)
  add(paste0("Tree-", s, " (balanced, CV-pruned min xerror)"), pred_tree(ft2, te))
  fu <- fit_tree(tr, vs, balanced = FALSE, rule = "1se", seed = 100 + s)
  add(paste0("Tree-", s, " (unweighted, CV-pruned 1-SE)"), pred_tree(fu, te))
}
# conjuntos de floresta (set 3, todas as variáveis)
m_bag <- fit_rf(tr, vars_set3, balanced = TRUE, bag = TRUE, seed = 11)
add("Bagging (balanced)", pred_rf(m_bag, te))
m_rfs <- fit_rf(tr, vars_set3, balanced = FALSE, bag = FALSE, seed = 12)
add("Random forest (standard)", pred_rf(m_rfs, te))
m_rfb <- fit_rf(tr, vars_set3, balanced = TRUE, bag = FALSE, seed = 13)
add("Random forest (balanced)", pred_rf(m_rfb, te))
m_bags <- fit_rf(tr, vars_set3, balanced = FALSE, bag = TRUE, seed = 14)
add("Bagging (standard)", pred_rf(m_bags, te))

tab <- do.call(rbind, res); print(round(tab, 3))
write.csv(round(tab, 4), file.path(saida, "holdout_metricas_thr0.5.csv"))
saveRDS(list(preds = preds, y01 = y01), file.path(saida, "holdout_preds.rds"))
