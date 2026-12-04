# bruno 1.0.0

## New functionality

- `bruno_compare()` compares the analytical beta-binomial prediction with a plug-in binomial prediction using the observed proportion or conditional beta mean, with optional evaluation of a subsequent observed count.
- `bruno_logistic()` fits a Bayesian Bernoulli logistic regression using the optional `rstanarm` backend. Its prediction method reports individual event probabilities and a posterior mixture of Poisson-binomial count distributions.

## Numerical and validation improvements

- Reject empty predictive-class labels, preserve missing class membership
  (including numeric `NaN` values), and reject collisions during conversion
  of distinct class labels to character strings.

- Avoid cancellation when updating the conditional beta parameter and reject unrepresentable initial beta parameters.
- Evaluate the beta-binomial PMF via log adjacent-probability ratios.
- Reject complex and multidimensional probability inputs and duplicate data column names. Bound full count distributions to 1,000,000 analytical cases or 1,000 logistic cases for computational feasibility.
- Include total, analysed and excluded case counts in printed summaries without changing the existing list fields.
- Add mathematical identity tests, published-example regression tests using sufficient statistics, and an optional Stan integration test.
- Add three vignettes covering the methodological foundations, practical implementation and extended predictive applications of the package.
