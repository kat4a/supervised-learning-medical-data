# Packages used in the labs. Run once before the lab scripts.
pkgs <- c("pROC", "klaR", "class", "MASS", "leaps", "glmnet", "pls",
          "tree", "randomForest", "gbm", "e1071")
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing)

# ElemStatLearn (SAheart and prostate data) is archived on CRAN,
# so it is installed from the CRAN archive.
if (!requireNamespace("ElemStatLearn", quietly = TRUE)) {
  install.packages(
    "https://cran.r-project.org/src/contrib/Archive/ElemStatLearn/ElemStatLearn_2015.6.26.2.tar.gz",
    repos = NULL, type = "source"
  )
}

invisible(lapply(c(pkgs, "ElemStatLearn"), library, character.only = TRUE))
