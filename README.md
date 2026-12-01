# Supervised statistical learning on medical data (R)

Lab work from the **Supervised Statistical Learning** course, MSc in Statistical Sciences (Data Science curriculum), University of Bologna, spring 2026.

Two medical datasets from `ElemStatLearn`:
- **SAheart**: coronary heart disease (`chd`) in South African men — classification
- **prostate**: log PSA level — regression

| Script | Topic | Methods |
|---|---|---|
| `Lab1.R` | Classification I | Logistic regression (full vs reduced model, CV error, ROC with `pROC`), Naïve Bayes (`klaR`), k-NN with standardisation (`class`) |
| `Lab2.R` | Classification II | LDA, comparison with logistic regression and QDA (`MASS`) |
| `Lab3.R` | Model selection | Best subset and forward selection (`leaps`), validation set and cross-validation, model selection for logistic regression |
| `Lab4.R` | Regularisation & dimension reduction | Ridge and LASSO (`glmnet`), principal components regression (`pls`, and by hand with `eigen`) |
| `Lab5.R` | Tree-based methods | Regression and classification trees with pruning (`tree`), bagging and random forests (`randomForest`), boosting (`gbm`) |
| `Lab6.R` | Support vector machines | Linear, radial and polynomial kernels; cost, gamma and degree tuned by cross-validation (`e1071`) |

`packs.R` loads every package used.

## How to run
```r
source("packs.R")   # load packages
source("Lab1.R")    # each lab runs on its own
```

Author: Ekaterina Koriakina · [LinkedIn](https://www.linkedin.com/in/katerina-koriakina)
