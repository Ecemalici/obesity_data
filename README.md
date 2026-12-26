# Predicting obesity levels from diet and physical condition

MSc coursework in R. The dataset has 2,111 people from Mexico, Peru and Colombia, with seven weight categories to predict from eating habits and physical condition.

| Script | Content |
|---|---|
| [`01_explore_and_prepare.R`](01_explore_and_prepare.R) | Cleaning, exploration, train/test split (run this first) |
| [`02_knn.R`](02_knn.R) | k-nearest neighbours with k = 1, 6 and 10, compared by accuracy, kappa and F1 |
| [`03_decision_tree.R`](03_decision_tree.R) | Decision trees with pruning |

Height and weight are among the inputs, and they largely define the weight category, so accuracy should be read with that in mind.

## Data

[Estimation of Obesity Levels Based on Eating Habits and Physical Condition](https://archive.ics.uci.edu/dataset/544), UCI Machine Learning Repository. The file is not included in this repository.
