# MSW-Financial-Sustainability-ML

Data and R code for the study **"Factors Associated with Financial Self-Sufficiency in Municipal Solid Waste Management: A Machine Learning Approach"** (under peer review).

*Dados e códigos em R do estudo sobre fatores associados à autossuficiência financeira do manejo de resíduos sólidos urbanos em 1.511 municípios brasileiros (SNIS 2021 + legislação municipal de cobrança).*

## What the study does

* **Outcome:** financial self-sufficiency = SNIS indicator **IN005 = FN222 / FN220 × 100** (revenue from fees and tariffs ÷ total municipal expenditure on MSW management); municipalities with **IN005 ≥ 100%** are self-sufficient (122 of 1,510 analysed municipalities, 8.1%; one municipality without IN005 is excluded).
* **Models:** decision trees (rpart), bagging and random forests (ranger) with class-imbalance handling (equal class priors / class-balanced bootstrap), logistic regression as reference.
* **Evaluation:** stratified 80/20 hold-out (seed 0) and repeated stratified cross-validation (10 × 5), with ROC-AUC, PR-AUC, balanced accuracy, Kappa, confusion matrices and a majority-class baseline. Positive class = self-sufficient.
* **Importance, stability and associations:** grouped permutation importance (decrease in AUC), 500-bootstrap tree stability, Wilson intervals, Fisher tests (Holm), Cramér's V, logistic regression.

## Repository structure

```
.
├── dados/
│   ├── DadosSNIS.csv               # 1,511 municipalities x 85 columns: SNIS 2021 variables + variables coded from municipal fee legislation
│   └── ibge_universo_5570.csv      # IBGE municipality list (code, name, UF, region, 2021 population) used for representativeness
├── 00_replicacao_original.R        # reproduces the first analysis and documents its problems (train-test contamination, pruning by resubstitution error)
├── 00b_perfil_dados.R              # data profiling; definition of IN005
├── 01_funcoes.R                    # variable dictionary, data preparation, models, metrics (sourced by the other scripts)
├── 02_holdout.R                    # 80/20 stratified split and hold-out evaluation
├── 03_cv_repetida.R                # repeated stratified cross-validation, permutation importance, structural vs. actionable predictors
├── 04_descritiva_associacoes.R     # sample description, associations, representativeness (IBGE universe)
├── 05_arvore_estabilidade.R        # final tree, 500-bootstrap stability, test-set bootstrap intervals
├── 06_figuras.R                    # figures (300 dpi)
├── 07_casos.R                      # state capitals and self-sufficient municipalities
├── 08_sensibilidade_limiar.R       # sensitivity to the outcome definition (IN005 > 100%, >= 75%)
├── 09_logisticas_finais.R          # logistic regressions (odds ratios)
├── 10_tabelas_manuscrito.R         # additional numbers for the tables
├── 11_exportar_dicionario.R        # exports the variable dictionary
├── Article-R-Script.qmd / .html    # Quarto report that reads the saved outputs (set `rodar_tudo: true` to re-run everything)
├── saidas/                         # outputs: CSV tables, saved model objects (.rds), logs, sessionInfo.txt
└── figuras/                        # figures (PNG and JPEG)
```

Figure files (`figuras/`) and the numbering used in the article: `Fig4_ROC_PR` = Figure 1, `Fig2_erro_validacao_cruzada` = Figure 2, `Fig1_arvore_final` = Figure 3, `Fig3_importancia_variaveis` = Figure 4, `FigS1_estabilidade_arvore` = Figure S1.

## Data

* **SNIS 2021** (*Sistema Nacional de Informações sobre Saneamento*, solid waste diagnosis, reference year 2021): financial, service and governance variables (columns such as `FN201`, `FN202`, `FN205`, `FN220`, `FN222`, `IN005`, `RenpGest.`, `FaixaPopulacional`, `Co008`, `Co154`, `Cs001`).
* **Municipal fee legislation:** variables describing the fee design (calculation criteria, services covered, collection-bill characteristics, taxpayer categories; columns `CL` ... `TIOT`), coded from tax codes, decrees, laws and resolutions of 1,511 municipalities consulted between March and December 2022. 1 = criterion present in the legislation.
* **IBGE:** municipality list and 2021 population estimates (public API), used only for the representativeness analysis.
* The variable dictionary (name used in the scripts, original column, group, source, description and distribution) is in [`saidas/dicionario_variaveis.csv`](saidas/dicionario_variaveis.csv).
* All data are public or derived from public legislation; there are no personal data.

## How to reproduce

Requirements: **R 4.6.1** (see `saidas/sessionInfo.txt`) and the packages `dplyr`, `readr`, `janitor`, `stringr`, `tibble`, `rpart`, `rpart.plot`, `ranger`, `pROC`, `PRROC`, `rsample`, `ggplot2`, `patchwork`, `scales`, `knitr`; `caret`, `randomForest` and `ipred` are used only by `00_replicacao_original.R`.

```bash
# run from the repository root, in this order
Rscript 02_holdout.R
Rscript 03_cv_repetida.R          # most time-consuming step (repeated cross-validation, permutation importance)
Rscript 04_descritiva_associacoes.R
Rscript 05_arvore_estabilidade.R  # 500 bootstrap trees
Rscript 06_figuras.R
Rscript 07_casos.R
Rscript 08_sensibilidade_limiar.R
Rscript 09_logisticas_finais.R
Rscript 10_tabelas_manuscrito.R
Rscript 11_exportar_dicionario.R
```

Every script locates the data and output folders relative to its own location, and random seeds are fixed in each script. The saved outputs in `saidas/` and `figuras/` are included, so the downstream scripts (e.g., `06_figuras.R`) and the Quarto report (`quarto render Article-R-Script.qmd`) can be run without repeating the time-consuming steps.

## License

* **Code** (R scripts, Quarto report): [MIT License](LICENSE).
* **Data compiled in this repository** (`dados/`) and the derived tables and figures (`saidas/`, `figuras/`): [Creative Commons Attribution 4.0 International (CC BY 4.0)](LICENSE-DATA.txt). Please attribute the associated article and the original sources below.
* The underlying public sources keep their own terms of use: SNIS (Brazilian Ministry of Cities, *Diagnóstico do manejo de resíduos sólidos urbanos*, 2021) and IBGE (municipality list and population estimates). Municipal legislation is public.
