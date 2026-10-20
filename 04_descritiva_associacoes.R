# =====================================================================
# 04_descritiva_associacoes.R
# Tabela descritiva da amostra, associações bivariadas (V de Cramér, Holm),
# regressão logística exploratória e representatividade (IBGE, 5.570 municípios)
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
saida <- file.path(dir_an, "saidas"); options(width = 160, digits = 4)
dat_all <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv")); dat <- dat_all[!is.na(dat_all$y), ]
dat$size_band <- factor(dat$pop_size_range, 1:5, c("<=30k", "30-100k", "100-250k", "250k-1M", ">1M"))

# ---------- 1. Desfecho -------------------------------------------------
cat("== Desfecho: IN005 >= 100% ==\n")
cat("Base:", nrow(dat_all), "| analisados:", nrow(dat), "| YES:", sum(dat$y == "YES"), sprintf("(%.1f%%)", 100 * mean(dat$y == "YES")),
    "| NOT:", sum(dat$y == "NOT"), sprintf("(%.1f%%)", 100 * mean(dat$y == "NOT")), "\n")
print(summary(dat$in005)); print(quantile(dat$in005, c(.1, .25, .5, .75, .9, .95), na.rm = TRUE))
cat("Mediana IN005 (%): YES vs NOT\n"); print(tapply(dat$in005, dat$y, median))
cat("Razão receita/despesa < 10%:", sum(dat$in005 < 10), "\n")
cat("Pop. total amostra (SNIS):", sum(dat$poptotal), "\n")

# ---------- 2. Associações bivariadas -------------------------------------
cramer_v <- function(tab) { chi <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic); sqrt(as.numeric(chi) / (sum(tab) * (min(dim(tab)) - 1))) }
set.seed(2025)
assoc <- function(var, rotulo) {
  tab <- table(dat[[var]], dat$y)
  p <- tryCatch(fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value, error = function(e) NA)
  ci <- t(sapply(seq_len(nrow(tab)), function(i) wilson(tab[i, "YES"], sum(tab[i, ]))))
  out <- data.frame(variavel = rotulo, nivel = rownames(tab), n = rowSums(tab), n_YES = tab[, "YES"],
                    pct_YES = 100 * tab[, "YES"] / rowSums(tab), IC_lo = 100 * ci[, 1], IC_hi = 100 * ci[, 2],
                    p_fisher = p, V_cramer = cramer_v(tab), row.names = NULL)
  out
}
dat$wgc_f <- factor(dat$wgc, 0:1, c("No", "Yes")); dat$fwb_f <- factor(dat$fwb, 0:1, c("No", "Yes"))
dat$fsptb_f <- factor(dat$fsptb, 0:1, c("No", "Yes")); dat$wc_f <- factor(dat$wc, 0:1, c("No", "Yes"))
dat$tbe_f <- factor(dat$tbe, 0:1, c("No", "Yes"))
A <- rbind(assoc("msc", "Fee collection mechanism"), assoc("resp_mang", "Management entity"), assoc("wgc_f", "Waste generation coefficient in fee formula (wgc)"),
           assoc("size_band", "Population size range"), assoc("regiao", "Region"), assoc("css", "Charges for special services"),
           assoc("swc", "Selective collection"), assoc("wc_f", "Water consumption in fee formula (wc)"))
pv <- A %>% distinct(variavel, p_fisher) %>% mutate(p_holm = p.adjust(p_fisher, "holm"))
A <- A %>% left_join(pv %>% select(variavel, p_holm), by = "variavel")
print(A %>% mutate(across(where(is.numeric), ~round(.x, 3))))
write.csv(A, file.path(saida, "descritiva_associacoes.csv"), row.names = FALSE)

# ---------- 3. Células do caminho da árvore (água/tarifa x wgc x gestão) -------
dat$msc2 <- factor(ifelse(dat$msc %in% c("Fee on water bill", "Tariff"), "Water bill / tariff", "IPTU or separate bill"))
dat$mgmt2 <- factor(ifelse(dat$resp_mang == "Autarchy (autonomous agency)", "Autarchy", "Other"))
cat("\n== Cruzamento mecanismo x wgc x entidade (n, YES, %YES) ==\n")
cel <- dat %>% group_by(msc2, wgc_f, mgmt2) %>% summarise(n = n(), YES = sum(y == "YES"), pct = 100 * YES / n, .groups = "drop")
cel$lo <- mapply(function(x, n) 100 * wilson(x, n)[1], cel$YES, cel$n); cel$hi <- mapply(function(x, n) 100 * wilson(x, n)[2], cel$YES, cel$n)
print(as.data.frame(cel %>% mutate(across(where(is.numeric), ~round(.x, 1)))))
write.csv(cel, file.path(saida, "celulas_msc_wgc_gestao.csv"), row.names = FALSE)

# ---------- 4. Regressão logística exploratória ---------------------------
dat$mgmt3 <- factor(ifelse(dat$resp_mang == "Direct public administration", "Direct public administration",
                    ifelse(dat$resp_mang == "Autarchy (autonomous agency)", "Autarchy", "Public/mixed company")),
                    levels = c("Direct public administration", "Autarchy", "Public/mixed company"))
dat$msc3 <- factor(ifelse(dat$msc %in% c("Fee on water bill", "Tariff"), "Water bill/tariff", as.character(dat$msc)),
                   levels = c("Specific fee on IPTU bill", "Specific fee on separate bill", "Water bill/tariff"))
dat$size_ord <- dat$pop_size_range
g <- glm(y ~ msc3 + mgmt3 + wgc_f + size_ord + regiao, data = dat, family = binomial())
est <- cbind(OR = exp(coef(g)), exp(suppressMessages(confint(g))), p = summary(g)$coefficients[, 4])
cat("\n== Regressão logística (YES = autossuficiente) ==\n"); print(round(est, 3))
cat("AIC:", AIC(g), " | n =", nobs(g), "| eventos =", sum(dat$y == "YES"), "\n")
write.csv(round(est, 4), file.path(saida, "logistica_OR.csv"))
# VIF-ish: correlação cruzada msc e flags
cat("\nColinearidade msc x flags (tabela cruzada):\n"); print(table(dat$msc, dat$fwb));

# ---------- 5. Representatividade (amostra x universo IBGE) --------------
u <- read.csv(file.path(dir_an, "dados", "ibge_universo_5570.csv"), stringsAsFactors = FALSE)
u$pop2021 <- suppressWarnings(as.numeric(u$pop2021)); u <- u[!is.na(u$pop2021), ]; cat("\nUniverso IBGE com população 2021:", nrow(u), "municípios; pop =", sum(u$pop2021), "\n")
u$regiao <- factor(c(N = "North", NE = "Northeast", CO = "Central-West", SE = "Southeast", S = "South")[u$regiao],
                   levels = c("North", "Northeast", "Central-West", "Southeast", "South"))
u$size_band <- cut(u$pop2021, c(-Inf, 30000, 100000, 250000, 1e6, Inf), labels = c("<=30k", "30-100k", "100-250k", "250k-1M", ">1M"), right = TRUE)
# códigos SNIS podem ter 6 dígitos (sem dígito verificador): comparar pelos 6 primeiros dígitos
u$cod6 <- floor(u$codigo / 10); dat_all$cod6 <- ifelse(dat_all$codigo >= 1e6, floor(dat_all$codigo / 10), dat_all$codigo)
u$incl <- u$cod6 %in% dat_all$cod6
cat("Incluídos encontrados no universo:", sum(u$incl), "de", nrow(dat_all), "\n")
cat("Códigos da amostra ausentes no IBGE:", setdiff(dat_all$codigo, u$codigo), "\n")
rep_reg <- u %>% group_by(regiao) %>% summarise(universo = n(), incluidos = sum(incl), pct_incl = 100 * incluidos / universo, pop_univ = sum(pop2021), pop_incl = sum(pop2021[incl]), pct_pop = 100 * pop_incl / pop_univ, .groups = "drop")
rep_sz <- u %>% group_by(size_band) %>% summarise(universo = n(), incluidos = sum(incl), pct_incl = 100 * incluidos / universo, pop_univ = sum(pop2021), pop_incl = sum(pop2021[incl]), pct_pop = 100 * pop_incl / pop_univ, .groups = "drop")
print(as.data.frame(rep_reg)); print(as.data.frame(rep_sz))
cat("TOTAL: incl =", sum(u$incl), sprintf("(%.1f%% dos municípios; %.1f%% da população)", 100 * mean(u$incl), 100 * sum(u$pop2021[u$incl]) / sum(u$pop2021)), "\n")
t_reg <- table(u$regiao, u$incl); t_sz <- table(u$size_band, u$incl)
cat("Qui-quadrado região x inclusão: p =", format.pval(chisq.test(t_reg)$p.value), " V =", round(cramer_v(t_reg), 3), "\n")
cat("Qui-quadrado porte x inclusão: p =", format.pval(chisq.test(t_sz)$p.value), " V =", round(cramer_v(t_sz), 3), "\n")
# região e porte conjuntamente (logística de inclusão)
gi <- glm(incl ~ regiao + size_band, data = u, family = binomial()); cat("\nRegressão de inclusão (OR):\n"); print(round(exp(cbind(OR = coef(gi), suppressMessages(confint(gi)))), 2))
write.csv(rep_reg, file.path(saida, "representatividade_regiao.csv"), row.names = FALSE)
write.csv(rep_sz, file.path(saida, "representatividade_porte.csv"), row.names = FALSE)
# distribuição da amostra por região/porte e %YES
cat("\n%YES por região e porte (amostra analisada):\n")
print(dat %>% group_by(regiao) %>% summarise(n = n(), YES = sum(y == "YES"), pct = round(100 * YES / n, 1)))
print(dat %>% group_by(size_band) %>% summarise(n = n(), YES = sum(y == "YES"), pct = round(100 * YES / n, 1)))

# ---------- 6. Tabela descritiva (Tabela 1 do manuscrito) ---------------
tab1 <- function(var, rotulo) {
  t <- table(dat[[var]], dat$y); data.frame(Characteristic = rotulo, Level = rownames(t), All = rowSums(t), Self_sufficient = t[, "YES"],
    Not_self_sufficient = t[, "NOT"], pct_col_all = round(100 * rowSums(t) / nrow(dat), 1), pct_row_YES = round(100 * t[, "YES"] / rowSums(t), 1), row.names = NULL)
}
T1 <- rbind(tab1("regiao", "Region"), tab1("size_band", "Population size range"), tab1("resp_mang", "Management entity (resp_mang)"),
            tab1("msc", "Fee collection mechanism (msc)"), tab1("wgc_f", "Waste generation coefficient in fee formula (wgc)"),
            tab1("css", "Charges for special services (css)"), tab1("swc", "Selective collection (swc)"))
write.csv(T1, file.path(saida, "tabela_descritiva_amostra.csv"), row.names = FALSE); print(T1)
saveRDS(list(A = A, cel = cel, est = est, rep_reg = rep_reg, rep_sz = rep_sz, T1 = T1), file.path(saida, "descritiva.rds"))
