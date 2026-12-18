 The study provides an empirical application using the Diamonds dataset. In the empirical
analysis, diamond prices are modelled using physical characteristics and quality-related
attributes. Particular attention is given to the strong correlations among variables such as
carat, length, width, and depth. The competing regression methods are evaluated using
root mean squared error (RMSE), mean absolute error (MAE), and the coefficient of
determination (R2). Cross-validation is employed to select the regularisation parameters
for the penalised regression methods.
The empirical results show that OLS achieves the best predictive performance, with a
test RMSE of 0.1375 and a test R2 of 0.9816. Lasso regression with the minimum cross
validation error performs comparably, obtaining a test RMSE of 0.1392 and a test R2 of
0.9811. The one-standard-error Lasso model reduces the number of selected predictors
from 23 to 17, illustrating the trade-off between model simplicity and predictive accuracy.
Ridge regression, in this application, produces comparatively higher prediction errors.
Overall, the study highlights that regularisation does not necessarily improve predic
tive performance in every setting, even when multicollinearity is present. The findings
emphasise the importance of evaluating regression methods in terms of both predictive
accuracy and model complexity.
Keywords: Linear regression, multicollinearity, ridge regression, LASSO.
