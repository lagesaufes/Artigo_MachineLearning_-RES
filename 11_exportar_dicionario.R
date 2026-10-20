args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
d <- ler_dados(file.path(dir_an, "dados", "DadosSNIS.csv"))
dd <- dicionario
dd$set <- ifelse(dd$nome %in% vars_set1, "1", ifelse(dd$nome %in% vars_set2, "2", ifelse(dd$nome %in% vars_set3, "3", "-")))
# nível de ausência/prevalência para cada preditor
dd$info <- sapply(dd$nome, function(n) {
  if (!n %in% names(d)) return("")
  x <- d[[n]]
  if (is.numeric(x) && all(na.omit(x) %in% c(0, 1))) sprintf("1 = %d (%.1f%%); NA = %d", sum(x == 1, na.rm = TRUE), 100 * mean(x == 1, na.rm = TRUE), sum(is.na(x)))
  else if (is.factor(x)) paste(names(table(x)), as.integer(table(x)), sep = ": ", collapse = "; ")
  else if (is.numeric(x)) sprintf("range %s-%s; NA = %d", min(x, na.rm = TRUE), max(x, na.rm = TRUE), sum(is.na(x)))
  else "" })
write.csv(dd, file.path(dir_an, "saidas", "dicionario_variaveis.csv"), row.names = FALSE, fileEncoding = "UTF-8")
sink(file.path(dir_an, "saidas", "sessionInfo.txt")); print(sessionInfo()); sink()
cat("ok\n")
