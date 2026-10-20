# Tabelas finais do manuscrito e suplemento (CSV) + hold-out da logística + IC de Wilson do total
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R")); options(width = 150, digits = 4)
saida <- file.path(dir_an, "saidas")
sp <- readRDS(file.path(saida, "split.rds")); tr <- sp$tr; te <- sp$te
# logística de referência no hold-out
mk <- function(d) { d$msc3 <- factor(ifelse(d$msc %in% c("Fee on water bill", "Tariff"), "Water bill/tariff", as.character(d$msc))); d$mgmt3 <- factor(ifelse(d$resp_mang == "Direct public administration", "Direct public administration", ifelse(d$resp_mang == "Autarchy (autonomous agency)", "Autarchy", "Public/mixed company"))); d }
tr2 <- mk(tr); te2 <- mk(te); te2$msc3 <- factor(te2$msc3, levels = levels(tr2$msc3)); te2$mgmt3 <- factor(te2$mgmt3, levels = levels(tr2$mgmt3))
g <- glm(y ~ msc3 + mgmt3 + wgc + pop_size_range, data = tr2, family = binomial()); p <- predict(g, te2, type = "response"); y01 <- as.integer(te2$y == "YES")
set.seed(4242); bm <- t(replicate(2000, { i <- sample(length(y01), replace = TRUE); c(auc_fast(y01[i], p[i]), prauc(y01[i], p[i])) }))
cat("Logística hold-out: AUC", round(auc_fast(y01, p), 3), "IC", round(quantile(bm[, 1], c(.025, .975), na.rm = TRUE), 3), "| PR-AUC", round(prauc(y01, p), 3), "| BA@0.5", round(metricas(y01, p)["Balanced_accuracy"], 3), "\n")
mm <- metricas(y01, p); write.csv(data.frame(AUC = auc_fast(y01, p), lo = quantile(bm[, 1], .025, na.rm = TRUE), hi = quantile(bm[, 1], .975, na.rm = TRUE), PR = prauc(y01, p), BA = mm["Balanced_accuracy"], TP = mm["TP"], FP = mm["FP"], TN = mm["TN"], FN = mm["FN"]), file.path(saida, "holdout_logistica.csv"), row.names = FALSE)
w <- wilson(122, 1510); cat("Total YES 122/1510 =", round(100 * 122 / 1510, 2), "% IC", round(100 * w, 2), "\n")
# mediana de IN005 por tipo de gestão nas capitais da amostra
cap <- read.csv(file.path(saida, "capitais_na_amostra.csv")); print(aggregate(in005 ~ resp_mang, cap, median)); print(table(cap$resp_mang))
