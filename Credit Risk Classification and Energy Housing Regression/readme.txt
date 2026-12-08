Abdul Hannan 473578
Stanisław Godlewski 473016
Machine Learning II
Sakowski
01.09.26
Machine Learning II Final Guide
This repository contains two machine learning projects:
Regression: Predict building heating load using architectural features.
Classification: Predict loan default risk using financial and demographic data.
Both notebooks are fully reproducible and include data preprocessing, model tuning,
evaluation, and visualizations.
Files:
- `Regression.csv` – Energy efficiency dataset (768 samples)
- `Classification.csv` – Synthetic loan approval dataset (45,000 samples)
- `Regression.ipynb` – Jupyter notebook for regression task
- `Classification.ipynb` – Jupyter notebook for classification task
Instructions:
1. Place all files in the same folder.
2. Download Classification and Regression csv files.
3. Open either `.ipynb` file in Jupyter Notebook.
4. Upload the respective Csv file for Classification and Regression.
5. Run all cells sequentially.
Tech Stack:
- Python 3
- pandas, NumPy
- scikit-learn
- XGBoost
- Matplotlib, Seaborn
- Jupyter Notebook / Google Colab
Reproducibility:
All results can be reproduced by running the notebooks from top to bottom.
Random seeds are fixed where applicable to ensure consistent results.
Results:
Classification: Loan Default Prediction
Best Model: XGBoost Classifier
● AUC: 0.975
The model can distinguish between borrowers who will default and those who won’t
with a 0.975 confidence rating.
● Accuracy: 92.9%
The model correctly classifies over 92% of all loan applicants.
● Precision (default class): 89%
When the model predicts a loan will default, it is correct 89% of the time.
● Recall (default class): 77%
The model identifies 77% of all actual default cases.
Regression: Building Heating Load Prediction
Best Model: Gradient Boosting Regressor
● RMSE: 0.524 kWh
On average, the model’s predictions are off by about 0.52 kilowatt-hours from the true
heating load.
● MAE: 0.386 kWh
The average absolute error is 0.39 kWh, meaning most predictions are within less
than half a kWh of the actual value.
● R²: 0.997
The model explains 99.7% of the variability in heating load based on building
features.
Conclusion:
● Gradient Boosting in regressions helps predict building energy use accurately,
supporting greener, smarter design.
● XGBoost in classifications makes loan decisions fairer and more reliable—even when
data is imbalanced.
Bibliography:
Chowdhury, U. (2022). Energy Efficiency Data Set. Kaggle.
https://www.kaggle.com/datasets/ujjwalchowdhury/energy-efficiency-data-set
Lo, T. (2024). Loan Approval Classification Dataset. Kaggle.
https://www.kaggle.com/datasets/taweilo/loan-approval-classification-data
Python API Reference — xgboost 1.7.5 documentation. (n.d.). Xgboost.readthedocs.io.
https://xgboost.readthedocs.io/en/stable/python/python_api.html#xgboost.XGBClassifier
scikit-learn. (2014). LogisticRegression. Scikit-Learn.org.
https://scikit-learn.org/stable/modules/generated/sklearn.linear_model.LogisticRegression.ht
ml
scikit-learn. (2018). 3.2.4.3.2. sklearn.ensemble.RandomForestRegressor — scikit-learn
0.20.3 documentation. Scikit-Learn.org.
https://scikit-learn.org/stable/modules/generated/sklearn.ensemble.RandomForestRegressor.ht
ml
scikit-learn. (2018). sklearn.model_selection.train_test_split — scikit-learn 0.20.3
documentation. Scikit-Learn.org.
https://scikit-learn.org/stable/modules/generated/sklearn.model_selection.train_test_split.html
scikit-learn. (2019). sklearn.model_selection.GridSearchCV — scikit-learn 0.22
Documentation. Scikit-Learn.org.
https://scikit-learn.org/stable/modules/generated/sklearn.model_selection.GridSearchCV.html
scikit-learn. (2019). sklearn.metrics.confusion_matrix — scikit-learn 0.21.3 documentation.
Scikit-Learn.org.
https://scikit-learn.org/stable/modules/generated/sklearn.metrics.confusion_matrix.html
scikit-learn. (2022). 3.4. Metrics and scoring: quantifying the quality of predictions.
Scikit-Learn.org.
https://scikit-learn.org/1.6/modules/model_evaluation.html
scikit-learn. (2024). RandomForestClassifier. Scikit-Learn.org.
https://scikit-learn.org/1.6/modules/generated/sklearn.ensemble.RandomForestClassifier.html
scikit-learn. (2025). GradientBoostingRegressor. Scikit-Learn.org.
https://scikit-learn.org/1.6/modules/generated/sklearn.ensemble.GradientBoostingRegressor.h
tml
scikit-learn (2026). Feature importances with a forest of trees. [online] scikit-learn.
Scikit-Learn.org.
https://scikit-learn.org/stable/auto_examples/ensemble/plot_forest_importances.html.