# R Programming Work

Statistics and machine learning exercises in R.

| Script | What it does |
| --- | --- |
| [Linear regression with ANOVA](LinearRegressionWithAnovaTesting.R) | Models lung capacity (FEV): outlier removal, ANOVA testing and ridge regression with cross-validation |
| [PCA](PCA/PCA.r) | Principal component analysis of the 2016 European Working Conditions Survey |
| [Bank classification](bank%20regression%20probelm/Classification%20problem.R) | Explores bank customer data and fits a random forest |
| [Student grades](student%20grading%20pridiction%20work/Grading%20Prediction.R) | Predicts final grades with a random forest and cross-validated linear regression |

## Running the scripts

```r
install.packages(c("ggplot2", "caTools", "caret", "randomForest", "glmnet", "DAAG", "lessR", "lattice", "e1071"))
```

The datasets aren't included. Each script reads its file from the working directory, for example `FEV.csv` or `bank.xls`.
