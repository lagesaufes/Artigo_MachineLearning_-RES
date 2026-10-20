# =====================================================================
# 01_funcoes.R  -  Funções da análise revisada (preparo, modelos, métricas)
# Versão revisada da análise (v2)
# =====================================================================
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(janitor)
  library(rpart); library(rpart.plot); library(ranger)
  library(pROC); library(PRROC); library(ggplot2)
})

# ---------------------------------------------------------------------
# 1. Dicionário de variáveis (um único conjunto de nomes: texto = código)
# ---------------------------------------------------------------------
# col_db  : coluna em DadosSNIS.csv (após janitor::clean_names)
# nome    : nome usado no artigo e nos scripts
# grupo   : bloco conceitual (usado na importância agrupada)
# origem  : "SNIS" (indicadores oficiais) ou "Legislação" (codificação documental dos autores)
dicionario <- tibble::tribble(
  ~nome,           ~col_db,              ~grupo,                        ~origem,      ~descricao,                                                                     ~confirmar,
  "resp_mang",     "renp_gest",          "Governance",                  "SNIS",       "Entity responsible for MSW management (direct public administration; autarchy [autonomous agency]; public company; mixed-capital company)", "",
  "pop_size_range","faixa_populacional", "Municipal size",              "SNIS",       "Population size range (1: <=30k; 2: 30-100k; 3: 100-250k; 4: 250k-1M; 5: >1M inhabitants)", "",
  "css",           "fn205",             "Fee scope",                   "SNIS",       "Charges for special services (yes/no)", "",
  "msc",           "fn202",             "Fee collection mechanism",    "SNIS",       "Type of fee collection (specific fee on property-tax bill; specific fee on separate bill; fee on water bill; tariff)", "",
  "pfi",           "fn201",             "(excluded: constant)",        "SNIS",       "Service fee indicator: 'yes' for all 1,511 municipalities (constant; not used in models)", "",
  "ua",            "ua",                "Fee calculation criteria",    "Legislation","Area units used in the fee calculation (fee per unit of area)",                                              "",
  "ar",            "fa",                "Fee calculation criteria",    "Legislation","Area bands (fee varies by band of area)",                                                  "",
  "lz",            "zn",                "Fee calculation criteria",    "Legislation","Location zone (fee varies by zone of the city)",                                                "",
  "su",            "us",                "Fee calculation criteria",    "Legislation","Property use (fee varies by category of use)",                                                 "",
  "ba",            "ac",                "Fee calculation criteria",    "Legislation","Built-up area",                                                   "",
  "sf",            "ml",                "Fee calculation criteria",    "Legislation","Property frontage (testada)",                                            "",
  "bs",            "pc",                "Fee calculation criteria",    "Legislation","Construction pattern (building standard)",                              "",
  "wc",            "ag",                "Fee calculation criteria",    "Legislation","Water consumption",                                            "",
  "fv",            "vf",                "Fee calculation criteria",    "Legislation","Fixed values",                                                                 "",
  "mfu",           "uf",                "Fee calculation criteria",    "Legislation","Fee expressed in municipal fiscal units",                                      "",
  "wgc",           "cp",                "Fee calculation criteria",    "Legislation","Fee formula includes a waste generation coefficient (coeficiente de producao de lixo) - a legal design feature, NOT per-capita waste generation", "",
  "fq",            "fq",                "Fee calculation criteria",    "Legislation","Service (collection) frequency",                      "",
  "ot2",           "ot2",               "Fee calculation criteria",    "Legislation","Other parameters used in the fee calculation",                                               "",
  "tb",            "tb",                "Fee calculation criteria",    "Legislation","Fee amount obtained from tabulated values (bands/tables)",                                  "",
  "fm",            "fm",                "Fee calculation criteria",    "Legislation","Fee amount obtained from a mathematical formula",                                  "",
  "wcol",          "cl",                "Services covered",            "Legislation","Fee covers waste collection",                                                  "",
  "tr",            "tr",                "Services covered",            "Legislation","Fee covers transportation",                                                    "",
  "fd",            "df",                "Services covered",            "Legislation","Fee covers final disposal",                                                    "",
  "stsw",          "vr",                "Services covered",            "Legislation","Fee covers street sweeping",                                                   "",
  "rm",            "cv",                "Services covered",            "Legislation","Fee covers road maintenance",                                                  "",
  "stc",           "lc",                "Services covered",            "Legislation","Fee covers stream cleaning",                                                   "",
  "gc",            "lg",                "Services covered",            "Legislation","Fee covers drainage-gallery cleaning",                                         "",
  "swc",           "cs001",             "Services covered",            "SNIS",       "Selective waste collection exists (yes/no)",                                   "",
  "nc",            "co008",             "Services covered",            "SNIS",       "Night-time collection (yes/no; 5.9% missing -> 'unknown')",                    "",
  "co154",         "co154",             "Services covered",            "SNIS",       "Public cleansing waste (RPU) collected together with household waste (RDO) (SNIS item CO154; yes/no)",                                                     "",
  "fsptb",         "iptu",              "Fee collection mechanism",    "Legislation","Specific fee on property-tax (IPTU) bill",                                     "",
  "tbe",           "tbe",               "Fee collection mechanism",    "Legislation","Fee on a specific bill",                                                       "",
  "tariff",        "tar",               "Fee collection mechanism",    "Legislation","Tariff",                                                                       "",
  "fwb",           "tba",               "Fee collection mechanism",    "Legislation","Fee on water bill",                                                            "",
  "fwsb",          "tbae",              "Fee collection mechanism",    "Legislation","Fee on water/sewage bill",                                                     "",
  "fciot",         "tiot",              "Fee collection mechanism",    "Legislation","Fee applied alone or together with other taxes",                               "",
  "re",            "re",                "Taxpayer categories",         "Legislation","Fee applies to residential properties",                                        "",
  "co",            "co",                "Taxpayer categories",         "Legislation","Fee applies to commercial properties",                                         "",
  "ind",           "in",                "Taxpayer categories",         "Legislation","Fee applies to industrial properties",                                         "",
  "se",            "se",                "Taxpayer categories",         "Legislation","Fee applies to service providers",                                             "",
  "vl",            "te",                "Taxpayer categories",         "Legislation","Fee applies to vacant land",                                                   "")

vars_set1 <- c("resp_mang","pop_size_range","css","msc","ua","ar","lz","su","ba","sf","bs","wc","fv","mfu","wgc")
vars_set2 <- c(vars_set1, "fq","ot2","wcol","tr","fd","stsw","rm","stc","gc","co154","swc","nc")
vars_set3 <- c(vars_set2, "fsptb","tbe","tariff","fwb","fwsb","fciot","re","co","se","vl","ind","tb","fm")
grupos <- dicionario %>% filter(nome %in% vars_set3) %>% select(nome, grupo)

# ---------------------------------------------------------------------
# 2. Leitura e preparo
# ---------------------------------------------------------------------
ler_dados <- function(caminho) {
  d <- read_csv(caminho, show_col_types = FALSE) %>% data.frame() %>% clean_names()
  out <- data.frame(codigo = d$codigo, uf_sigla = d$uni_fed, poptotal = d$poptotal,
                    in005 = d$in005, fn220 = d$fn220, fn222 = d$fn222)
  fac <- function(x) factor(trimws(x))
  out$resp_mang <- fac(d$renp_gest)
  levels(out$resp_mang) <- c(`Adm.publicaDireta`="Direct public administration", `Autarquia`="Autarchy (autonomous agency)",
                             `EmpresaPublica`="Public company", `SociedadeMistacomAdmPu`="Mixed-capital company")[levels(out$resp_mang)]
  out$pop_size_range <- as.numeric(d$faixa_populacional)
  out$css <- factor(trimws(d$fn205), levels = c("N","S"), labels = c("No","Yes"))
  out$msc <- fac(d$fn202)
  levels(out$msc) <- c(`TaxaEspecificaIPTU`="Specific fee on IPTU bill", `TaxaboletoEspec.`="Specific fee on separate bill",
                       `TaxBoletoAgua`="Fee on water bill", `Tarifa`="Tariff")[levels(out$msc)]
  out$swc  <- factor(trimws(d$cs001), levels = c("N","S"), labels = c("No","Yes"))
  out$nc   <- factor(trimws(d$co008), levels = c("N","S"), labels = c("No","Yes"))
  out$nc   <- addNA(out$nc); levels(out$nc)[is.na(levels(out$nc))] <- "Unknown"
  out$co154 <- factor(trimws(d$co154), levels = c("N","S"), labels = c("No","Yes"))
  bin <- c(ua="ua", ar="fa", lz="zn", su="us", ba="ac", sf="ml", bs="pc", wc="ag", fv="vf", mfu="uf", wgc="cp", fq="fq", ot2="ot2",
           tb="tb", fm="fm", wcol="cl", tr="tr", fd="df", stsw="vr", rm="cv", stc="lc", gc="lg", fsptb="iptu", tbe="tbe", tariff="tar",
           fwb="tba", fwsb="tbae", fciot="tiot", re="re", co="co", se="se", vl="te", ind="in")
  for (n in names(bin)) out[[n]] <- as.numeric(d[[bin[[n]]]])
  # região (a partir da UF)
  reg <- c(AC="North",AP="North",AM="North",PA="North",RO="North",RR="North",TO="North",
           AL="Northeast",BA="Northeast",CE="Northeast",MA="Northeast",PB="Northeast",PE="Northeast",PI="Northeast",RN="Northeast",SE="Northeast",
           DF="Central-West",GO="Central-West",MT="Central-West",MS="Central-West",
           ES="Southeast",MG="Southeast",RJ="Southeast",SP="Southeast", PR="South",RS="South",SC="South")
  out$regiao <- factor(reg[out$uf_sigla], levels = c("North","Northeast","Central-West","Southeast","South"))
  # desfecho: autossuficiência = IN005 >= 100 (receita de taxas/tarifas >= despesa da prefeitura com RSU)
  out$y <- factor(ifelse(is.na(out$in005), NA, ifelse(out$in005 >= 100, "YES", "NOT")), levels = c("NOT","YES"))
  out
}

# imputação simples (só 1-2 NAs por coluna binária): moda do TREINO, aplicada a treino e teste
imput_fit <- function(tr, vars) {
  lapply(setNames(vars, vars), function(v) {
    x <- tr[[v]]
    if (is.factor(x)) names(which.max(table(x))) else if (all(na.omit(x) %in% c(0,1))) as.numeric(names(which.max(table(x)))) else median(x, na.rm = TRUE)
  })
}
imput_apply <- function(d, im) {
  for (v in names(im)) { x <- d[[v]]; if (is.factor(x)) { x[is.na(x)] <- im[[v]] ; d[[v]] <- x } else { x[is.na(x)] <- im[[v]]; d[[v]] <- x } }
  d
}

# ---------------------------------------------------------------------
# 3. Modelos
# ---------------------------------------------------------------------
# Árvore: priors balanceados (trata o desbalanceamento), poda por validação cruzada (regra do 1-EP)
fit_tree <- function(dat, vars, balanced = TRUE, cp_min = 0.001, rule = c("1se","min"), seed = 1, maxdepth = 5) {
  rule <- match.arg(rule)
  set.seed(seed)
  parms <- if (balanced) list(prior = c(0.5, 0.5), split = "gini") else list(split = "gini")
  fit <- rpart(reformulate(vars, "y"), data = dat, method = "class", parms = parms,
               control = rpart.control(minsplit = 20, minbucket = 10, cp = cp_min, xval = 10, maxdepth = maxdepth))
  cpt <- fit$cptable
  i_min <- which.min(cpt[, "xerror"])
  i_sel <- if (rule == "min") i_min else min(which(cpt[, "xerror"] <= cpt[i_min, "xerror"] + cpt[i_min, "xstd"]))
  pr <- prune(fit, cp = cpt[i_sel, "CP"] * 1.0000001)
  # em caso de raiz apenas, prune() devolve a raiz
  attr(pr, "full") <- fit; attr(pr, "cp_sel") <- cpt[i_sel, "CP"]; attr(pr, "nsplit_sel") <- cpt[i_sel, "nsplit"]
  pr
}
pred_tree <- function(fit, newdata) {
  p <- predict(fit, newdata, type = "prob")[, "YES"]
  as.numeric(p)
}

# Floresta: balanced = amostragem estratificada balanceada por árvore (Balanced Random Forest);
# bag = TRUE -> Bagging (mtry = p)
fit_rf <- function(dat, vars, balanced = TRUE, bag = FALSE, num.trees = 500, mtry = NULL, min.node.size = 5, seed = 1) {
  n1 <- sum(dat$y == "YES"); n0 <- sum(dat$y == "NOT")
  p <- length(vars); mt <- if (bag) p else if (is.null(mtry)) max(1, floor(sqrt(p))) else mtry
  args <- list(formula = reformulate(vars, "y"), data = dat[, c("y", vars)], num.trees = num.trees, mtry = mt,
               min.node.size = min.node.size, probability = TRUE, seed = seed, respect.unordered.factors = "order",
               num.threads = 2)
  # ranger: sample.fraction por classe é relativa ao n TOTAL. Balanceado: n1 obs. de cada classe por árvore, com reposição
  if (balanced) { args$sample.fraction <- rep(n1 / (n0 + n1), 2); args$replace <- TRUE } else { args$replace <- TRUE }
  do.call(ranger, args)
}
pred_rf <- function(fit, newdata) predict(fit, newdata)$predictions[, "YES"]

# ---------------------------------------------------------------------
# 4. Métricas
# ---------------------------------------------------------------------
auc_fast <- function(y01, p) { # Mann-Whitney
  n1 <- sum(y01 == 1); n0 <- sum(y01 == 0); if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(p); (sum(r[y01 == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
prauc <- function(y01, p) {
  if (length(unique(p)) == 1) return(mean(y01))   # preditor constante = prevalência
  PRROC::pr.curve(scores.class0 = p[y01 == 1], scores.class1 = p[y01 == 0])$auc.davis.goadrich
}
metricas <- function(y01, p, thr = 0.5) {
  pred <- as.integer(p >= thr)
  tp <- sum(pred == 1 & y01 == 1); fp <- sum(pred == 1 & y01 == 0)
  tn <- sum(pred == 0 & y01 == 0); fn <- sum(pred == 0 & y01 == 1)
  n <- length(y01)
  sens <- ifelse(tp + fn > 0, tp / (tp + fn), NA); spec <- ifelse(tn + fp > 0, tn / (tn + fp), NA)
  ppv <- ifelse(tp + fp > 0, tp / (tp + fp), NA);  npv <- ifelse(tn + fn > 0, tn / (tn + fn), NA)
  acc <- (tp + tn) / n; pe <- ((tp + fp) * (tp + fn) + (tn + fn) * (tn + fp)) / n^2
  kappa <- ifelse(pe < 1, (acc - pe) / (1 - pe), NA)
  f1 <- ifelse(!is.na(ppv) && !is.na(sens) && (ppv + sens) > 0, 2 * ppv * sens / (ppv + sens), NA)
  den <- sqrt(as.numeric(tp + fp) * (tp + fn) * (tn + fp) * (tn + fn)); mcc <- ifelse(den > 0, (tp * tn - fp * fn) / den, 0)
  c(AUC = auc_fast(y01, p), PR_AUC = prauc(y01, p), Accuracy = acc, Balanced_accuracy = mean(c(sens, spec), na.rm = TRUE),
    Sensitivity = sens, Specificity = spec, PPV = ppv, NPV = npv, F1 = f1, Kappa = kappa, MCC = mcc,
    TP = tp, FP = fp, TN = tn, FN = fn)
}

wilson <- function(x, n, z = 1.96) {
  if (n == 0) return(c(NA, NA)); p <- x / n; d <- 1 + z^2 / n
  c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d,
    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)
}

# partição estratificada repetida
strat_folds <- function(y, K = 5, seed = 1) {
  set.seed(seed); f <- integer(length(y))
  for (cl in levels(y)) { idx <- which(y == cl); f[idx] <- sample(rep_len(1:K, length(idx))) }
  f
}
