# From odds ratios to prediction in R

How much does the choice of classification threshold change the story a model tells? In a study of **420 observations** from a coronary heart disease dataset, I used logistic regression to examine both the associations in the data and the errors a classifier makes when it turns probabilities into labels.

[Read the project narrative](Project1.qmd) · [Inspect the R analysis](Project.qmd) · [Explore the ten data columns](chd.csv)

## Inside the analysis

```mermaid
flowchart TD
    A["420 observations and nine predictors"] --> B["Inspect distributions, missingness and correlations"]
    B --> C["Fit and compare logistic models"]
    C --> D["Check fit and interpret coefficients"]
    C --> E["Select a threshold from the ROC curve"]
    E --> F["Count false positives and false negatives"]
    B --> G["Cross-validate a four-predictor model"]
    G --> H["Examine performance across folds"]
```

The [project report](Project1.qmd) separates two evaluations. The first uses the fitted model to examine the consequences of choosing a cutoff. The second uses five folds to assess a smaller model with age, tobacco use, LDL and family history.

| Evaluation in the report | Accuracy | Sensitivity | Specificity |
| --- | ---: | ---: | ---: |
| Fitted model at the selected cutoff | 69% | 83% | 61% |
| Four-predictor model, five-fold average | 65% | 77% | 59% |

The first row shows why accuracy alone is a poor summary here. The model recognizes a larger share of positive cases than negative cases. The cross-validation code reuses a threshold chosen on the full dataset, so the fold results are exploratory. A prospective evaluation would choose the cutoff within each training fold and reserve independent observations for a final test.

## Explore the course work

- [Study design and odds ratios](HW3_686_Final.pdf) develops the contingency-table calculations behind the regression coefficients.
- [Bank subscriptions](HW4.qmd) uses [31,647 records](deposit-1.csv) to explore how subscription rates vary by customer characteristics.
- [Wholesale customer segmentation](hw5.pdf) shows how scaling and the choice of spending variables affect k-means clusters. The saved report includes the results. Its original wholesale input file is external.

To work through the main project, open [Project.qmd](Project.qmd) in an R environment with Quarto and run the chunks from the repository root. The analysis loads plotting and data manipulation packages alongside `car`, `arm`, `ResourceSelection`, `pROC`, `caret`, `margins` and `pdp`. Individual lecture scripts have their own inputs.

Namit Shrivastava · SURV 616/686 coursework. The classification exercise is intended for statistical study and has no clinical validation.
