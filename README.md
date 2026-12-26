# Predicting obesity levels from diet and physical condition

MSc coursework in R. The dataset has 2,111 people from Mexico, Peru and Colombia, with seven weight categories to predict from eating habits and physical condition.

| Script | Content |
|---|---|
| [`u2550212_DS7003_CW_QDA.R`](u2550212_DS7003_CW_QDA.R) | Cleaning, exploration, train/test split (run this first) |
| [`u2550212_DS7003_CW_KNN.R`](u2550212_DS7003_CW_KNN.R) | k-nearest neighbours with k = 1, 6 and 10, compared by accuracy, kappa and F1 |
| [`u2550212_DS7003_CW_RegressionTree.R`](u2550212_DS7003_CW_RegressionTree.R) | Decision trees with pruning |

Height and weight are among the inputs, and they largely define the weight category, so accuracy should be read with that in mind.

## Data

[Estimation of Obesity Levels Based on Eating Habits and Physical Condition](https://archive.ics.uci.edu/dataset/544), UCI Machine Learning Repository. The file is not included in this repository.
