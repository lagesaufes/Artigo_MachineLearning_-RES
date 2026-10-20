# Modelos logísticos finais (associações ajustadas) para a Tabela do manuscrito e o Material Suplementar
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R")); options(width = 150, digits = 3)
d <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv")); d <- d[!is.na(d$y), ]
d$msc3 <- factor(ifelse(d$msc %in% c("Fee on water bill", "Tariff"), "Water bill/tariff", as.character(d$msc)), levels = c("Specific fee on IPTU bill", "Specific fee on separate bill", "Water bill/tariff"))
d$mgmt3 <- factor(ifelse(d$resp_mang == "Direct public administration", "Direct public administration", ifelse(d$resp_mang == "Autarchy (autonomous agency)", "Autarchy", "Public/mixed company")), levels = c("Direct public administration", "Autarchy", "Public/mixed company"))
d$wgc_f <- factor(d$wgc, 0:1, c("No", "Yes"))
fit <- function(form, nm) { g <- glm(form, data = d, family = binomial()); ci <- suppressMessages(confint(g))
  tb <- data.frame(model = nm, term = names(coef(g)), OR = exp(coef(g)), lo = exp(ci[, 1]), hi = exp(ci[, 2]), p = summary(g)$coefficients[, 4], row.names = NULL)
  tb$AIC <- AIC(g); tb$n <- nobs(g); tb }
A <- fit(y ~ msc3 + mgmt3 + wgc_f + pop_size_range, "B: no region")
B <- fit(y ~ msc3 + mgmt3 + wgc_f + pop_size_range + regiao, "C: with region")
r <- rbind(A, B); print(r[r$term != "(Intercept)", ], row.names = FALSE)
write.csv(r, file.path(dir_an, "saidas", "logistica_final.csv"), row.names = FALSE)
cat("\nNordeste: eventos =", sum(d$y[d$regiao == "Northeast"] == "YES"), "de", sum(d$regiao == "Northeast"), "\n")
# autarquia/empresa x mecanismo
cat("\n% YES: mgmt3 x msc2 (n)\n"); d$msc2 <- ifelse(d$msc3 == "Water bill/tariff", "Water/tariff", "IPTU/separate")
print(as.data.frame(d %>% dplyr::group_by(mgmt3, msc2) %>% dplyr::summarise(n = dplyr::n(), YES = sum(y == "YES"), pct = round(100 * YES / n, 1), .groups = "drop")))
# capitais: mediana IN005 por tipo de gestão
