XGBoost Classifiers for Identifying Sleep and target child-directed speech (tCDS) / other-directed speech (ODS) in LENA daylong recordings.

Try the app here: 
[https://kachergis.shinyapps.io/classify_cds_ods/](https://kachergis.shinyapps.io/classify_cds_ods/)

> [!WARNING]
> **tCDS/ODS labels from this app between August 2022 and 17 November 2026 are wrong. Please re-run your data.**
>
> From August 2022 until the fix on 17 November 2026 ([fb18716](https://github.com/kachergis/classify_cds_ods/commit/fb18716)), the app ran an early tCDS model. That model was trained with clock time as an extra, first input, so it expects 9 features, but the app gave it only the 8 LENA features. Every feature landed one slot off. This is not the model described in the paper.
>
> - **Affected:** the `cds_prob` / `cds_pred` (tCDS vs ODS) columns. About 30–40% of labels change with the correct model: 31% on the example data, and 42% on one published dataset.
> - **Not affected:** the sleep predictions (`sleep_prob` / `sleep_pred`).
> - **Also fixed:** if an uploaded file had rows with missing values, earlier versions could attach predictions to the wrong rows.
>
> If you used the app in that period, re-upload your files to get corrected labels. The app now runs the 8-feature model from the paper, and checks the model's expected features when it starts. My apologies for the error. Please get in touch if you have questions.

For details or to cite, please refer to:

Bang, J. Y., Kachergis, G., Weisleder, A., & Marchman, V. A. (2023). An automated classifier for periods of sleep and target-child-directed speech from LENA recordings. *Language Development Research, 3*(1), 211–248. [https://doi.org/10.34842/xmrq-er43](https://doi.org/10.34842/xmrq-er43)
