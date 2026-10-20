# Perfil dos dados: tipos, NAs, níveis, definição de IN005, faixas populacionais
suppressPackageStartupMessages({library(readr); library(dplyr); library(janitor)})
options(width = 160)
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
d0 <- read_csv(file.path(dir_an, "dados", "DadosSNIS.csv"), show_col_types = FALSE)
d <- d0 %>% data.frame() %>% clean_names()

cat("== Perfil por coluna ==\n")
perf <- data.frame(
  col = names(d),
  classe = sapply(d, function(x) class(x)[1]),
  n_na = sapply(d, function(x) sum(is.na(x))),
  pct_na = round(100 * sapply(d, function(x) mean(is.na(x))), 1),
  n_unicos = sapply(d, function(x) length(unique(na.omit(x)))),
  exemplo = sapply(d, function(x) paste(head(unique(na.omit(x)), 5), collapse = " | "))
)
print(perf, row.names = FALSE)

cat("\n== IN005 = FN222 / FN220 * 100 ? ==\n")
calc <- 100 * d$fn222 / d$fn220
ok <- !is.na(calc) & !is.na(d$in005)
cat("n comparáveis:", sum(ok), " | max |dif| =", max(abs(calc[ok] - d$in005[ok])), " | correl =", cor(calc[ok], d$in005[ok]), "\n")
cat("IN005 NA:", sum(is.na(d$in005)), " -> codigo IBGE:", d$codigo[is.na(d$in005)], " fn222:", d$fn222[is.na(d$in005)], " fn220:", d$fn220[is.na(d$in005)], "\n")
cat("FN220 = FN218 + FN219?  ")
ok2 <- !is.na(d$fn218) & !is.na(d$fn219) & !is.na(d$fn220); cat(sum(ok2), "casos; max|dif| =", max(abs(d$fn218[ok2] + d$fn219[ok2] - d$fn220[ok2])), "\n")

cat("\n== Faixa populacional x pop total ==\n")
print(d %>% group_by(faixa_populacional) %>% summarise(n = n(), min = min(poptotal, na.rm = TRUE), max = max(poptotal, na.rm = TRUE)))
cat("\n== UF ==\n"); print(table(d$uni_fed))
cat("\nPopulação total da amostra:", sum(d$poptotal, na.rm = TRUE), "\n")
cat("\n== Variáveis binárias 0/1: frequências ==\n")
bin <- c("cl","tr","df","vr","cv","lc","lg","ot1","re","co","in","se","te","ua","fa","zn","fq","us","ml","pc","ag","vf","ot2","cp","ac","uf","tb","fm","iptu","tbe","tar","tba","tbae","tiot")
for (b in bin) cat(sprintf("%-6s", b), paste(names(table(d[[b]], useNA = "ifany")), table(d[[b]], useNA = "ifany"), sep = ":", collapse = "  "), "\n")
cat("\nTabela cruzada fn202 x flags de arrecadação:\n")
print(table(d$fn202, d$iptu, dnn = c("fn202", "iptu"))); print(table(d$fn202, d$tba, dnn = c("fn202", "tba"))); print(table(d$fn202, d$tar, dnn=c("fn202","tar")))
print(table(d$fn202, d$tbe, dnn = c("fn202", "tbe"))); print(table(d$fn202, d$tbae, dnn = c("fn202", "tbae")))
cat("\nrenp_gest:\n"); print(table(d$renp_gest, useNA = "ifany"))
cat("\nco154 / swc(cs001) / co008 / fn205:\n"); print(table(d$co154, useNA="ifany")); print(table(d$cs001, useNA="ifany")); print(table(d$co008, useNA="ifany")); print(table(d$fn205, useNA="ifany"))
write.csv(perf, file.path(dir_an, "saidas", "perfil_colunas.csv"), row.names = FALSE)
