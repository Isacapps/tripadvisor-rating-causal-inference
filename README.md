# Do TripAdvisor ratings bring more views to hotels?

We compare hotels in Rome rated above 4 bubbles with similar hotels rated 4 or less, using propensity score matching in R.

**In short:** the evidence is weak. The estimated effect is small and positive, but significant in only one model out of five.

## Data

3,206 hotels in Rome, December 2019: 1,831 above 4 bubbles and 1,375 at 4 or below. Very few hotels have any views (168), so the outcome is log(1 + views).

## Matching

Hotels above 4 bubbles have more awards and higher prices, so a direct comparison would be misleading. After matching, the two groups are similar:

![Differences between the groups before and after matching](images/balance_before_after_matching.png)

## Results

![Estimated effects](images/estimated_effects.png)

| Model | Effect | p-value |
|---|---|---|
| Nearest neighbor, 1 control (main model) | 0.026 | 0.18 |
| Nearest neighbor, 4 controls | 0.027 | 0.12 |
| Mahalanobis distance | 0.037 | 0.03 |
| Without the awards given for good reviews | 0.030 | 0.11 |
| Only hotels with stars | 0.070 | 0.09 |

TripAdvisor rounds the average score to the nearest half bubble. Hotels just below and just above 4.25 are similar but show 4 or 4.5 bubbles: comparing them (regression discontinuity on all 4,599 hotels in the dataset) shows no jump in views (−0.009, p = 0.95).

**Limits:** one city, one month, very few views. Matching cannot account for characteristics we do not observe.

## Files

- `hotel_rating_matching.R`: full analysis
- `presentation.pdf`: project slides, updated with the corrected results
- `images/`: figures created by the script
- `data/tripadvisor_hotels_rome.xlsx`: dataset

Data: Pokryshevskaya and Antipov (2020), [Mendeley Data](https://data.mendeley.com/datasets/6t6nv9z9mm/1), CC BY 4.0, saved here as an Excel file. The authors study the same question in [this paper](https://ssrn.com/abstract=3745552).

## Authors

Isabella Cappiello, Maria Doka, Samuela Paci, Martina Pagan. Causal Inference and Impact Evaluation (Prof. Jacopo Bonan), University of Brescia, 2023–2024.

*Revised in December 2026. The first version (effect 0.009, p = 0.62) counted hotels without stars as 4 and 5 star hotels. The comparison at 4.25 was added later.*
