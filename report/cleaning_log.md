## Data Cleaning Log

| Issue | Rows affected | Decision | Reason |
|---|---|---|---|
| `EDUCATION` codes 0, 5, 6 undocumented; 4 = "others" | 468 | Combined into "Other/Unknown" | All four groups are small (14–280 rows) and default rates are unstable. Combined default rate is 7.05%, much lower than other groups, so rows are kept. |
| `MARRIAGE` code 0 undocumented; 3 = "others" | 377 | Combined into "Other/Unknown" | Both groups are small. Before merging: code 0 had 54 rows (9.26% default), code 3 had 323 rows (26.0% default). Merging hides this difference, but the combined group is only ~1% of the data. |
| `PAY_0`–`PAY_6` code -2 undocumented | 2,759 (Sept) | Interpreted as "No balance / low activity" | In September, 25.2% of these clients had a zero bill and 7.6% a negative bill (overpaid); the rest had small bills (median NT$1,179). **This is an inference, not an official definition.** |
| `PAY_0`–`PAY_6` code 0 undocumented | 14,737 (Sept) | Interpreted as "Revolving" | All September bills are positive with a high median (NT$49,605), consistent with clients carrying a revolving balance. **This is an inference, not an official definition.** |
| `PAY_0` delays of 2–8 months | 3,130 | Combined into "2+ months late" | Default rates are all high (50–78%), and groups for 3–8 months are too small (9–322 rows) to be stable. |
| New feature: `months_late_6m` | — | Count of months (out of 6) with a delay of 1+ months | Captures repayment history beyond a single month. |

Final dataset: **30,000 rows** (no rows removed).
