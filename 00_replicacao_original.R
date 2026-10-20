# =====================================================================
# 00_replicacao_original.R
# Objetivo: reproduzir EXATAMENTE as análises da versão submetida
# (Article-R-Script.qmd) para auditar as Tabelas 1 e 2 e as Figuras 1-3
# antes de qualquer alteração. NÃO corrige nada: replica o fluxo original,
# inclusive seus problemas, e registra diagnósticos.
# =====================================================================
suppressPackageStartupMessages({
  library(rpart); library(rpart.plot); library(caret); library(dplyr)
  library(readr); library(janitor); library(rsample); library(ipred)
  library(randomForest); library(pROC)
})
options(width = 140)
args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
dados <- file.path(dir_an, "dados", "DadosSNIS.csv")
saida <- file.path(dir_an, "saidas")
dir.create(saida, showWarnings = FALSE)

DadosSNIS <- read_csv(dados, show_col_types = FALSE)
df <- DadosSNIS %>% data.frame() %>% janitor::clean_names()

cat("Dimensões:", dim(df), "\n")
cat("\nIN005 resumo (autossuficiência financeira, %):\n"); print(summary(df$in005))
cat("NA em in005:", sum(is.na(df$in005)), "\n")
cat("in005 >= 100:", sum(df$in005 >= 100, na.rm = TRUE), "\n")
cat("in005 < 100:",  sum(df$in005 < 100,  na.rm = TRUE), "\n")

# --- construção original da variável resposta ----------------------
df <- df %>% rename(y = in005) %>%
  mutate(y = ifelse(y >= 100, "YES", "NOT")) %>%
  mutate(y = ifelse(is.na(y), "NOT", y))
df$y <- as.factor(df$y)
cat("\nDistribuição de y (original):\n"); print(table(df$y)); print(round(prop.table(table(df$y)), 4))

df$uni_fed <- as.factor(df$uni_fed)
df$pop_size_rang <- as.factor(df$faixa_populacional)
df$resp_mang <- as.factor(df$renp_gest)
df$pfi <- as.factor(df$fn201)
df$msc <- as.factor(df$fn202)
df$css <- as.factor(df$fn205)
df$fn224 <- as.factor(df$fn224)
df$nc <- as.factor(df$co008)
df$co131 <- as.factor(df$co131)
df$co154 <- as.factor(df$co154)
df$co021 <- as.factor(df$co021)
df$swc <- as.factor(df$cs001)
df$ua <- as.numeric(df$ua); df$ar <- as.numeric(df$fa); df$lz <- as.numeric(df$zn)
df$su <- as.numeric(df$us); df$ba <- as.numeric(df$ac); df$sf <- as.numeric(df$ml)
df$wc <- as.numeric(df$ag); df$fv <- as.numeric(df$vf); df$bs <- as.numeric(df$pc)
df$wgc <- as.numeric(df$cp); df$mfu <- as.numeric(df$uf); df$wcol <- as.numeric(df$cl)
df$stsw <- as.numeric(df$vr); df$rm <- as.numeric(df$cv); df$stc <- as.numeric(df$lc)
df$gc <- as.numeric(df$lg); df$fsptb <- as.numeric(df$iptu); df$tariff <- as.numeric(df$tar)
df$fwb <- as.numeric(df$tba); df$fwsb <- as.numeric(df$tbae); df$fciot <- as.numeric(df$tiot)
df$vacantLand <- as.numeric(df$te)

cat("\nNíveis de msc (fn202):\n"); print(table(df$msc, useNA = "ifany"))
cat("\nNíveis de resp_mang (renp_gest):\n"); print(table(df$resp_mang, useNA = "ifany"))
cat("\npfi (fn201):\n"); print(table(df$pfi, useNA = "ifany"))
cat("\nwgc (cp) valores:\n"); print(table(df$wgc, useNA = "ifany"))

set.seed(0)
split <- initial_split(df, prop = 0.8, strata = y)
df_train <- training(split); df_test <- testing(split)
cat("\nTreino:", nrow(df_train), " Teste:", nrow(df_test), "\n")
print(table(df_train$y)); print(table(df_test$y))

# --- Modelos (exatamente como no script submetido) -------------------
Modelo_Tree <- rpart(y ~ resp_mang + ua + ar + lz + su + ba + sf + wc + fv + bs + wgc + pop_size_rang + css + msc + pfi,
                     data = df, method = "class", xval = 10, minsplit = 20, minbucket = 10, cp = 0.005)
Modelo_Tree2 <- rpart(y ~ resp_mang + ua + ar + lz + su + ba + sf + wc + fv + bs + wgc + pop_size_rang + css + msc + pfi +
                        fq + wc + fv + ot2 + mfu + wcol + tr + df + stsw + rm + stc + gc + co154 + swc,
                      data = df_train, method = "class", xval = 10, minsplit = 2, cp = 0.0078)
Modelo_Tree3 <- rpart(y ~ resp_mang + ua + ar + lz + su + ba + sf + bs + wgc + pop_size_rang + css + msc + pfi + fq + wc + fv +
                        ot2 + mfu + wcol + tr + df + stsw + rm + stc + gc + co154 +
                        swc + fsptb + tbe + tariff + fwb + fwsb + fciot + re + co + se + vacantLand + `in` + tb + fm,
                      data = df, method = "class", xval = 10, minsplit = 20, minbucket = 10, cp = 0.0075)
cat("\n== printcp Tree3 (original; ajustada com data = df, ou seja, TODO o banco) ==\n"); printcp(Modelo_Tree3)
cat("\n== printcp Tree1 (original; data = df) ==\n"); printcp(Modelo_Tree)
cat("\n== printcp Tree2 (original; data = df_train) ==\n"); printcp(Modelo_Tree2)

# poda original: cp com MENOR 'rel error' (erro de resubstituição!)
best_cp  <- Modelo_Tree$cptable[which.min(Modelo_Tree$cptable[, "rel error"]), "CP"]
best_cp2 <- Modelo_Tree2$cptable[which.min(Modelo_Tree2$cptable[, "rel error"]), "CP"]
best_cp3 <- Modelo_Tree3$cptable[which.min(Modelo_Tree3$cptable[, "rel error"]), "CP"]
cat("\nbest_cp (T1,T2,T3) =", best_cp, best_cp2, best_cp3, "\n")
p1 <- prune.rpart(Modelo_Tree, best_cp); p2 <- prune.rpart(Modelo_Tree2, best_cp2); p3 <- prune.rpart(Modelo_Tree3, best_cp3)

df_test$y <- as.factor(df_test$y)
m1 <- confusionMatrix(predict(p1, df_test, type = "class"), df_test$y)
m2 <- confusionMatrix(predict(p2, df_test, type = "class"), df_test$y)
m3 <- confusionMatrix(predict(p3, df_test, type = "class"), df_test$y)

set.seed(1245)
Mod_Bagg1 <- bagging(y ~ renp_gest + ua + fa + zn + su + ba + sf + bs + wgc + faixa_populacional + css + msc + fq + wc + fv + ot2 +
                       uf + wcol + tr + df + stsw + rm + stc + gc + fsptb + tbe + tariff + fwb + fwsb + fciot + re + co + se +
                       vacantLand + tb + fm, data = df_train, nbagg = 200, coob = TRUE,
                     control = rpart.control(minsplit = 10, cp = 0.015))
cat("\nBagging OOB misclassification error:", round(Mod_Bagg1$err, 3), "\n")
cb <- confusionMatrix(predict(Mod_Bagg1, newdata = df_test, type = "class"), df_test$y)

df_train_clean <- df_train
for (col in names(df_train_clean)) if (any(is.na(df_train_clean[[col]]))) {
  v <- df_train_clean[[col]]
  if (is.numeric(v)) df_train_clean[[col]][is.na(v)] <- mean(v, na.rm = TRUE)
}
set.seed(1245)
Rfor_mod <- randomForest(y ~ renp_gest + ua + fa + zn + su + ba + sf + bs + wgc + faixa_populacional + css + msc + fq + wc + fv + ot2 +
                           uf + wcol + tr + df + stsw + rm + stc + gc + fsptb + tbe + tariff + fwb + fwsb + fciot + re + co + se +
                           vacantLand + tb + fm, data = df_train_clean, importance = TRUE, ntree = 500, mtry = 10)
cat("\nRF OOB:\n"); print(Rfor_mod)
dft <- df_test
for (col in names(dft)) if (is.numeric(dft[[col]]) && any(is.na(dft[[col]]))) dft[[col]][is.na(dft[[col]])] <- mean(df_train[[col]], na.rm = TRUE)
pr <- tryCatch(predict(Rfor_mod, newdata = dft, type = "class"), error = function(e) { cat("RF predict error:", conditionMessage(e), "\n"); NULL })
cr <- if (!is.null(pr)) confusionMatrix(pr, df_test$y) else NULL

tab <- cbind(`TREE-1` = c(round(m1$overall, 3), round(m1$byClass, 3)),
             `TREE-2` = c(round(m2$overall, 3), round(m2$byClass, 3)),
             `TREE-3` = c(round(m3$overall, 3), round(m3$byClass, 3)),
             Bagg1    = c(round(cb$overall, 3), round(cb$byClass, 3)),
             RanFor   = if (!is.null(cr)) c(round(cr$overall, 3), round(cr$byClass, 3)) else NA)
cat("\n== TABELA 1 REPLICADA ==\n"); print(tab)
cat("\n== Matrizes de confusão no teste (linhas = predito, colunas = observado) ==\n")
for (nm in c("m1", "m2", "m3", "cb")) { cat(nm, "\n"); print(get(nm)$table) }
cat("\nPositive class usada pelo caret (Sensitivity refere-se a):", m3$positive, "\n")

# Tree-3: estrutura e importância (modelo original = df completo)
cat("\n== Tree-3 original: nós terminais ==\n"); print(Modelo_Tree3)
cat("\n== variable.importance Tree-3 original ==\n"); print(round(Modelo_Tree3$variable.importance, 2))
cat("\nErro de resubstituição Tree-3 na amostra toda:",
    round(mean(predict(Modelo_Tree3, df, type = "class") != df$y), 4), "\n")
cat("Erro Tree-3 no TESTE (que fez parte do treino!):", round(1 - m3$overall["Accuracy"], 4), "\n")
cat("Observações do TESTE que estavam no treino de Tree-3 (data = df): ", nrow(df_test), "de", nrow(df_test), "\n")

saveRDS(list(tab = tab, split = split), file.path(saida, "replicacao_original.rds"))
write.csv(tab, file.path(saida, "tabela1_replicada.csv"))
