# Reproducibility inputs for Step1

`cleaning_lasso_reference/` contains the seven CSV files used by the existing Step1 script:

- `raw_file_md5.csv`: checksums of the three unmodified CDC XPORT files.
- `analysis_reference.csv`: saved derived variables and eligibility flags, aligned by respondent sequence number (SEQN), checked against the new raw-data rebuild.
- `outer_PSU_folds.csv` and `inner_PSU_folds.csv`: recorded primary sampling unit (PSU) assignments for the original nested cross-validation split.
- `previous_coefficients.csv`, `previous_CV.csv`, and `previous_selection.csv`: expected original coefficients, validation summaries, and penalty/selection choices, checked with numerical tolerances.

The raw files under `data/raw/` drive cleaning. The script constructs the model matrix and refits the models; the reference coefficients and predictions are not supplied to the optimizer. The 20-repeat stability experiment regenerates new PSU partitions from the recorded seeds and does not use the original fold ledger as its repeated split assignments.

Keep this folder alongside the Step1 script when extracting or copying the project. No separate handoff ZIP is required.
