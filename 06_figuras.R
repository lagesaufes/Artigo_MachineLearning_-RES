# =====================================================================
# 06_figuras.R - Figuras revisadas (300 dpi, PNG + JPEG), paleta Okabe-Ito
# =====================================================================
args <- commandArgs(trailingOnly = FALSE); f <- sub("^--file=", "", args[grep("^--file=", args)])
dir_an <- if (length(f)) dirname(normalizePath(f)) else getwd()
source(file.path(dir_an, "01_funcoes.R"))
suppressPackageStartupMessages({library(patchwork); library(scales)})
saida <- file.path(dir_an, "saidas"); fig <- file.path(dir_an, "figuras"); dir.create(fig, showWarnings = FALSE)
OI <- c(blue = "#0072B2", orange = "#E69F00", green = "#009E73", verm = "#D55E00", sky = "#56B4E9", purple = "#CC79A7", yellow = "#F0E442", grey = "#7F7F7F")
base_th <- theme_bw(base_size = 10) + theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = 10),
                                            legend.position = "bottom", legend.title = element_blank())
salvar <- function(p, nome, w, h) {
  ggsave(file.path(fig, paste0(nome, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(fig, paste0(nome, ".jpg")), p, width = w, height = h, dpi = 300, bg = "white", device = "jpeg", quality = 95)
}
sp <- readRDS(file.path(saida, "split.rds")); tr <- sp$tr; te <- sp$te

# ---------------- Figura 1: árvore final (treino), desenhada em ggplot -------------------------------
ft <- readRDS(file.path(saida, "arvore_final.rds"))$ft
fr <- ft$frame; ids <- as.integer(rownames(fr)); isleaf <- fr$var == "<leaf>"
# linha de ft$splits correspondente à divisão PRIMÁRIA de cada nó interno (depois vêm competidoras e substitutas)
prim_row <- integer(0); off <- 0
for (j in which(!isleaf)) { prim_row <- c(prim_row, off + 1); off <- off + 1 + fr$ncompete[j] + fr$nsurrogate[j] }
names(prim_row) <- ids[!isleaf]
lab_cat <- function(node, side) {                      # rótulo do ramo (categórico) a partir de csplit
  r <- ft$splits[prim_row[as.character(node)], ]; var <- rownames(ft$splits)[prim_row[as.character(node)]]
  lv <- attr(ft, "xlevels")[[var]]; dir <- ft$csplit[r["index"], seq_along(lv)]
  paste(lv[dir == side], collapse = " or ")
}
short <- c(`Specific fee on IPTU bill` = "IPTU bill", `Specific fee on separate bill` = "separate bill", `Fee on water bill` = "water bill", Tariff = "tariff",
           `Direct public administration` = "direct public adm.", `Autarchy (autonomous agency)` = "autarchy", `Public company` = "public company", `Mixed-capital company` = "mixed-capital co.")
shorten <- function(x) { for (k in names(short)) x <- gsub(k, short[[k]], x, fixed = TRUE); x }
# posições: folhas igualmente espaçadas na ordem das folhas; nós internos = média dos filhos
ord <- ids[isleaf]; xpos <- setNames(rep(NA_real_, length(ids)), ids); xpos[as.character(ord)] <- seq_along(ord)
depth <- floor(log2(ids)); names(depth) <- ids
for (i in rev(ids[!isleaf])) xpos[as.character(i)] <- mean(xpos[as.character(c(2 * i, 2 * i + 1))])
nodes <- data.frame(id = ids, x = as.numeric(xpos[as.character(ids)]), y = -as.numeric(depth[as.character(ids)]), leaf = isleaf,
                    n = fr$n, yes = fr$yval2[, 3], stringsAsFactors = FALSE)
nodes$pct <- 100 * nodes$yes / nodes$n
nodes$txt <- sprintf("n = %d
%d self-sufficient
(%.1f%%)", nodes$n, nodes$yes, nodes$pct)
edges <- do.call(rbind, lapply(ids[!isleaf], function(i) {
  v <- as.character(fr$var[ids == i])
  pn <- nodes[nodes$id == i, ]
  mk <- function(child, lbl) { cn <- nodes[nodes$id == child, ]; data.frame(x0 = pn$x, y0 = pn$y, x1 = cn$x, y1 = cn$y, lbl = lbl) }
  if (v == "pop_size_range") { l <- "<= 30k inhabitants"; r <- "> 30k inhabitants"
  } else { l <- shorten(lab_cat(i, 1)); r <- shorten(lab_cat(i, 3)) }
  vname <- c(msc = "Fee collection", resp_mang = "Management", pop_size_range = "Size")[v]
  rbind(mk(2 * i, paste0(l)), mk(2 * i + 1, paste0(r)))
}))
vlab <- data.frame(id = ids[!isleaf], lab = c(msc = "Fee collection", resp_mang = "Management entity", pop_size_range = "Population size")[as.character(fr$var[!isleaf])])
vlab <- merge(vlab, nodes, by = "id")
p1 <- ggplot() +
  geom_segment(data = edges, aes(x = x0, y = y0 - 0.14, xend = x0, yend = (y0 + y1) / 2 + 0.0), colour = "#555555") +
  geom_segment(data = edges, aes(x = x0, y = (y0 + y1) / 2, xend = x1, yend = (y0 + y1) / 2), colour = "#555555") +
  geom_segment(data = edges, aes(x = x1, y = (y0 + y1) / 2, xend = x1, yend = y1 + 0.14), colour = "#555555") +
  geom_label(data = edges, aes(x = x1, y = (y0 + y1) / 2 - 0.0, label = stringr::str_wrap(lbl, 16)), size = 2.8, label.size = 0, fill = "white", lineheight = 0.9, vjust = 0.5) +
  geom_label(data = nodes, aes(x = x, y = y, label = txt, fill = pct), size = 3, lineheight = 0.95, label.padding = unit(0.28, "lines"), colour = "black", label.r = unit(0.25, "lines")) +
  geom_label(data = vlab, aes(x = x, y = y + 0.27, label = lab), size = 3, fontface = "bold", colour = "#333333", fill = "white", label.size = 0, label.padding = unit(0.1, "lines")) +
  scale_fill_gradient(low = "#EAF3FA", high = "#2E86C1", limits = c(0, 32), name = "% self-sufficient", guide = guide_colourbar(barwidth = 7, barheight = 0.5, title.position = "top")) +
  scale_x_continuous(expand = expansion(add = 0.55)) + scale_y_continuous(expand = expansion(add = c(0.3, 0.45))) +
  theme_void(base_size = 10) + theme(legend.position = "bottom", plot.margin = margin(4, 4, 4, 4))
salvar(p1, "Fig1_arvore_final", 7.2, 5.4)

# ---------------- Figura 2: erro de validação cruzada ------------------------------
cpt_df <- function(fit, rotulo, sel_nsplit) {
  d <- as.data.frame(attr(fit, "full")$cptable); d$painel <- rotulo; d$sel <- d$nsplit == sel_nsplit; d
}
fu <- fit_tree(tr, vars_set3, balanced = FALSE, rule = "1se", seed = 103, cp_min = 0.001)
fb <- fit_tree(tr, vars_set3, balanced = TRUE, rule = "1se", seed = 103, cp_min = 0.001)
D <- rbind(cpt_df(fu, "A. Unweighted classes", attr(fu, "nsplit_sel")),
           cpt_df(fb, "B. Balanced class priors", attr(fb, "nsplit_sel")))
lim <- do.call(rbind, lapply(split(D, D$painel), function(d) { i <- which.min(d$xerror); data.frame(painel = d$painel[1], y = d$xerror[i] + d$xstd[i]) }))
p2 <- ggplot(D, aes(nsplit, xerror)) +
  geom_hline(data = lim, aes(yintercept = y), linetype = "dashed", colour = OI["grey"]) +
  geom_hline(yintercept = 1, colour = "#BBBBBB", linewidth = 0.4) +
  geom_linerange(aes(ymin = xerror - xstd, ymax = xerror + xstd), colour = OI["blue"]) +
  geom_line(colour = OI["blue"]) + geom_point(aes(shape = sel, size = sel), colour = OI["blue"], fill = "white", stroke = 0.9) +
  scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 19), labels = c("Not selected", "Selected (smallest tree within 1 SE of the minimum)")) +
  scale_size_manual(values = c(`FALSE` = 2, `TRUE` = 3.2), guide = "none") +
  scale_x_continuous(breaks = function(l) unique(round(pretty(l, n = 6))), expand = expansion(mult = 0.06)) +
  facet_wrap(~painel, scales = "free_x") +
  labs(x = "Number of splits in the tree", y = "Cross-validated relative error (mean ± 1 SE)") +
  base_th + theme(strip.text = element_text(hjust = 0, face = "bold"), strip.background = element_blank())
salvar(p2, "Fig2_erro_validacao_cruzada", 7.2, 3.6)

# ---------------- Figura 3: importância ---------------------------------------------
ig <- read.csv(file.path(saida, "cv_importancia_grupos.csv")); iv <- read.csv(file.path(saida, "cv_importancia_variaveis.csv"))
rot <- c(resp_mang = "Management entity (resp_mang)", pop_size_range = "Population size range", msc = "Fee collection mechanism (msc)",
         se = "Fee applies to service providers (se)", fwb = "Fee on water bill (fwb)", fq = "Service frequency in fee (fq)", co154 = "Public waste collected with household waste (co154)",
         gc = "Fee covers drainage cleaning (gc)", swc = "Selective collection (swc)", fv = "Fixed values in fee (fv)", wgc = "Waste generation coefficient (wgc)",
         ba = "Built area in fee (ba)", fsptb = "Fee on IPTU bill (fsptb)", nc = "Night-time collection (nc)", fwsb = "Fee on water/sewage bill (fwsb)",
         wc = "Water consumption in fee (wc)", rm = "Fee covers road maintenance (rm)", mfu = "Municipal fiscal unit (mfu)", ot2 = "Other fee criteria (ot2)")
rl <- function(v) ifelse(v %in% names(rot), rot[v], v)
gcols <- c(Governance = OI[["blue"]], `Municipal size` = OI[["orange"]], `Fee collection mechanism` = OI[["green"]], `Services covered` = OI[["sky"]],
           `Fee calculation criteria` = OI[["purple"]], `Taxpayer categories` = OI[["verm"]], `Fee scope` = OI[["grey"]])
ig <- ig[ig$group != "Fee scope", ]; ig$group <- factor(ig$group, levels = rev(ig$group[order(ig$mean_dAUC)]))
pA <- ggplot(ig, aes(mean_dAUC, group, fill = group)) + geom_col(width = 0.65) + scale_fill_manual(values = gcols, guide = "none") +
  geom_errorbar(aes(xmin = mean_dAUC - se, xmax = mean_dAUC + se), width = 0.25, colour = "#333333", orientation = "y") + geom_vline(xintercept = 0, colour = "#333333") +
  labs(x = "Decrease in AUC (mean ± 1 SE)", y = NULL, title = "A. Variable groups (random forest)") + base_th
gmap <- grupos
iv <- merge(iv, gmap, by.x = "variable", by.y = "nome", all.x = TRUE); iv <- head(iv[order(-iv$mean_dAUC), ], 12)
iv$lab <- factor(rl(iv$variable), levels = rev(rl(iv$variable)))
pB <- ggplot(iv, aes(mean_dAUC, lab, fill = grupo)) + geom_col(width = 0.65) +
  geom_errorbar(aes(xmin = mean_dAUC - se, xmax = mean_dAUC + se), width = 0.25, colour = "#333333", orientation = "y") + geom_vline(xintercept = 0, colour = "#333333") +
  scale_fill_manual(values = gcols, breaks = names(gcols)[1:6]) + guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = "Decrease in AUC when permuted (mean ± 1 SE)", y = NULL, title = "B. Top 12 individual variables (random forest)") + base_th
ftimp <- readRDS(file.path(saida, "arvore_final.rds"))$ft$variable.importance
ti <- data.frame(variable = names(ftimp), imp = 100 * ftimp / sum(ftimp)); ti <- head(ti[order(-ti$imp), ], 8)
ti <- merge(ti, gmap, by.x = "variable", by.y = "nome", all.x = TRUE); ti <- ti[order(-ti$imp), ]; ti$lab <- factor(rl(ti$variable), levels = rev(rl(ti$variable)))
pC <- ggplot(ti, aes(imp, lab, fill = grupo)) + geom_col(width = 0.65) + scale_fill_manual(values = gcols, guide = "none") +
  labs(x = "Tree importance (%)", y = NULL, title = "C. Tree in Figure 3") + base_th + theme(axis.text.y = element_text(size = 7.5))
p3 <- (pA | pC) / pB + plot_layout(heights = c(0.85, 1.2), guides = "collect") & theme(legend.position = "bottom", legend.text = element_text(size = 7.5))
salvar(p3, "Fig3_importancia_variaveis", 7.2, 8.0)

# ---------------- Figura 4: ROC e Precisão-Recall (previsões fora da amostra, CV repetida) ----------------
cv <- readRDS(file.path(saida, "cv_oof.rds")); oof <- cv$oof; y01 <- cv$y01
mods <- c("Random forest (balanced)", "Tree-3 (balanced)", "Logistic (msc3+mgmt3+wgc+size)")
lab <- c("Random forest (balanced)", "Decision tree, Tree-3 (balanced)", "Logistic regression (reference)")
roc_d <- do.call(rbind, lapply(seq_along(mods), function(i) { r <- roc(y01, oof[, mods[i], 1], quiet = TRUE); data.frame(modelo = sprintf("%s (AUC = %.2f)", lab[i], as.numeric(auc(r))), fpr = 1 - r$specificities, tpr = r$sensitivities) }))
roc_d$modelo <- factor(roc_d$modelo, levels = unique(roc_d$modelo))
pr_d <- do.call(rbind, lapply(seq_along(mods), function(i) { p <- oof[, mods[i], 1]; pc <- PRROC::pr.curve(scores.class0 = p[y01 == 1], scores.class1 = p[y01 == 0], curve = TRUE)
  data.frame(modelo = sprintf("%s (PR-AUC = %.2f)", lab[i], pc$auc.davis.goadrich), recall = pc$curve[, 1], precision = pc$curve[, 2]) }))
pr_d$modelo <- factor(pr_d$modelo, levels = unique(pr_d$modelo))
cl <- c(OI[["blue"]], OI[["verm"]], OI[["green"]]); lt <- c("solid", "dashed", "dotdash")
pR <- ggplot(roc_d, aes(fpr, tpr, colour = modelo, linetype = modelo)) + geom_abline(slope = 1, intercept = 0, colour = "#999999") + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = cl) + scale_linetype_manual(values = lt) + coord_equal() + guides(colour = guide_legend(nrow = 3), linetype = guide_legend(nrow = 3)) +
  labs(x = "1 - specificity", y = "Sensitivity (self-sufficient class)", title = "A. ROC curve") + base_th + theme(legend.text = element_text(size = 7.5))
pP <- ggplot(pr_d, aes(recall, precision, colour = modelo, linetype = modelo)) + geom_hline(yintercept = mean(y01), colour = "#999999") + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = cl) + scale_linetype_manual(values = lt) + coord_cartesian(ylim = c(0, 0.5)) + guides(colour = guide_legend(nrow = 3), linetype = guide_legend(nrow = 3)) +
  annotate("text", x = 0.99, y = 0.485, label = sprintf("Grey line: majority-class baseline
(precision = prevalence = %.3f)", mean(y01)), hjust = 1, vjust = 1, size = 2.8, colour = "#555555", lineheight = 0.95) +
  labs(x = "Recall (sensitivity)", y = "Precision", title = "B. Precision-recall curve") + base_th + theme(legend.text = element_text(size = 7.5))
salvar(pR + pP, "Fig4_ROC_PR", 7.2, 4.4)

# ---------------- Figura S: estabilidade da árvore (bootstrap) ------------------------------
uv <- read.csv(file.path(saida, "estabilidade_arvore_variaveis.csv")); rt <- read.csv(file.path(saida, "estabilidade_arvore_raiz.csv"))
uv <- head(uv, 12); uv$variavel <- factor(uv$variavel, levels = rev(uv$variavel)); rt <- head(rt[order(-rt$pct), ], 6); rt$raiz <- factor(rt$raiz, levels = rev(rt$raiz))
sA <- ggplot(uv, aes(pct_boot, variavel)) + geom_col(fill = OI["blue"], width = 0.65) + scale_x_continuous(limits = c(0, 100)) +
  labs(x = "% of 500 bootstrap trees using the variable in at least one split", y = NULL, title = "A. Variables used in splits") + base_th
sB <- ggplot(rt, aes(pct, raiz)) + geom_col(fill = OI["orange"], width = 0.65) + scale_x_continuous(limits = c(0, 100)) +
  labs(x = "% of 500 bootstrap trees", y = NULL, title = "B. Variable at the root split") + base_th
salvar(sA + sB, "FigS1_estabilidade_arvore", 7.2, 3.8)
cat("figuras ok\n")
