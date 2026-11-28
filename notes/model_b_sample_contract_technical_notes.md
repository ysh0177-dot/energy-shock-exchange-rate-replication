# R2.9 Technical Closeout

## 1. Status

R2_9_00 exact-sample contract: CLOSED / PASS

R2_9_01 wild cluster bootstrap: CLOSED / PASS

R2_9_02 Driscoll–Kraay inference: CLOSED / PASS

R2_9_03 baseline two-way VCOV provenance audit: CLOSED / PASS

Overall R2.9 technical repair: CLOSED / PASS


## 2. Scope of the closeout

This closeout establishes that:

1. the Model B horizon-specific estimation samples are unified and frozen;
2. the frozen key-term point estimates are reproduced on those exact samples;
3. the baseline two-way clustered, wild-cluster-bootstrap, and
   Driscoll–Kraay inference paths are separately reproducible and traceable;
4. the source and numerical effect of the baseline Model B PSD corrections
   have been identified.

This closeout does NOT establish that the three inference procedures yield
the same significance conclusions.

It also does NOT establish that a PSD regularization proves statistical
validity of an otherwise non-positive-semidefinite raw covariance matrix.

Separate warning-provenance items belonging to R2.1 or R2.2, if still open,
are outside the scope of this R2.9 closeout.


## 3. Exact-sample contract

Authoritative sample-contract producer:

修改稿/R/R2_9_00_build_model_b_sample_contract.R

Producer SHA256:

0f670e352179966a2f7eaf2b66853302429fcc957a025d771d3b3cae5db837ec

Sample-contract SHA256:

986a4d0dd5b92734557956ef7e7fa834e80eadc3dc8b0e28e4fe3be4933afad6

Exact sample-keys SHA256:

40931d24be9d2001b7aa48b389482c21d3676755cbf53c797fd00dd7234bcc17

Contract-audit SHA256:

f8d041c3b2f24287376e894938b5382f5bcb2a39683ca309f685e85d9af0972d

All horizons h=0:12 use the frozen Model B exact country-month support.

Observation counts decline from 5,520 at h=0 to 5,280 at h=12,
with 20 countries at every horizon.


## 4. Wild-cluster-bootstrap closeout

Authoritative producer:

修改稿/R/R2_9_01_wild_bootstrap_model_b.R

Producer SHA256:

de18459870ad0591c78558022b7af8dac619594623f6edd33b014bff0225d955

Wild-result SHA256:

789dc4b34678a055b97b14e0dbc12c9179f79c018e6cae9e8ccf414a0e5f6803

Implementation frozen as:

- B = 9,999
- cluster = iso3
- Rademacher weights
- base RNG seed = 20260501
- dqrng seed = 20260501
- sampling = dqrng
- engine = R
- nthreads = 1
- conf_int = FALSE

The historical PRE implementation is not guaranteed to be exactly
reproducible because it did not explicitly seed dqrng.

The revised implementation is reproducible under the frozen settings.


## 5. Driscoll–Kraay closeout

R2_9_02: CLOSED / PASS.

The final producer completed two identical FINAL runs.

The implementation uses:

- the same frozen horizon-specific Model B samples;
- country and date fixed effects;
- Driscoll–Kraay covariance estimation;
- horizon-specific bandwidth L_h = h + 1;
- explicit K.fixef = "full".

The horizon-specific bandwidth and K.fixef specification are explicit
features of the revised DK implementation and are not the legacy fixest
defaults.

DK results must be interpreted separately from wild bootstrap and baseline
two-way clustering.


## 6. Baseline two-way VCOV provenance

Authoritative baseline Model B producer:

scripts_R/08_panel_lp_heterogeneity.R

SHA256:

80bf8e2cd2c44973310f2326e46b18c6dda8a236e1a5b0900356b388098f7033

Authoritative baseline result SHA256:

8f3731f6ead63795f85e87503d14d70dfbe307fedba78d0a8c34153dcccd6a78

R2_9_03 producer:

修改稿/R/R2_9_03_audit_baseline_two_way_vcov_warnings.R

Producer SHA256:

d5e8581ba227e553afefe6eec4c381a415853d13dde9f4666a551ef306db031b

R2_9_03 outputs:

diagnostics:
f703a2a0ecf9ba47110b5bf9791d03cb8da4cc280466ca545a3e87a7a3111b62

result check:
184a4dc8eeca73327c53fca40d73e43d1c51c131eb67b40b8e79d8ba52786ccf

conditions:
59585cb979c3c351d355717a1366038efdafde8d58ac1eb669aa83b0a40bede4

audit:
8047f01f56968630de71ca14412453f4547ef47b6ea7563190eb2e95c938e553


## 7. R2_9_03 replication result

26/26 Model B model-horizon fits use the frozen exact horizon samples.

52/52 frozen key-term result rows reproduce:

- estimates;
- standard errors;
- p-values;
- 95% confidence intervals;
- sample metadata.

The 52 rows comprise:

- one frozen B1 key term per horizon;
- three frozen B2 key terms per horizon.

This statement does not refer to every control-variable coefficient
estimated inside the models.

All 52 confidence intervals were reproduced using fixest::confint().
No normal-approximation fallback was used.

The stored baseline covariance matrices match the explicit
vcov_fix = TRUE matrices for all 26 model-horizon fits.


## 8. Raw non-PSD covariance matrices

Two of the 26 raw two-way clustered Model B covariance matrices were
non-positive-semidefinite before fixest regularization:

- Model B2, h=0;
- Model B2, h=1.

The remaining 24 model-horizon covariance matrices were clean under the
R2_9_03 audit.

For B2 h=0:

- raw minimum eigenvalue ≈ -1.41e-8;
- correction relative to the overall raw VCOV maximum element ≈ 1.10e-5;
- a PSD-correction warning was separately captured.

For B2 h=1:

- raw minimum eigenvalue ≈ -1.21e-8;
- correction relative to the overall raw VCOV maximum element ≈ 6.87e-6;
- PSD correction was detected with no separately captured notification.

No inference is made about the package's internal notification logic.


## 9. Effect of PSD correction on the target triple interaction

Source:

修改稿/results/tables/R2_9_03_baseline_two_way_result_check.csv

SHA256:

184a4dc8eeca73327c53fca40d73e43d1c51c131eb67b40b8e79d8ba52786ccf

For the B2 triple-interaction term:

### h=0

raw SE ≈ 0.000148

corrected SE ≈ 0.000183

SE change ≈ +23.54%

variance change ≈ +52.6%

### h=1

raw SE ≈ 0.000225

corrected SE ≈ 0.000246

SE change ≈ +9.35%

variance change ≈ +19.6%

Therefore, although the covariance-matrix adjustment is small relative to
the overall VCOV scale, its impact on the target triple-interaction standard
error is not negligible, especially at h=0.

Within Model B2, the corresponding SE changes for the other frozen key terms
are much smaller:

- oil_supply × exposure:
  approximately +0.21% at h=0 and approximately 0.00% at h=1;

- exposure × GPT:
  approximately +1.19% at h=0 and approximately +0.48% at h=1.

These comparisons are retained as internal audit evidence.

Raw non-PSD covariance matrices are not used as an alternative formal
inference procedure.


## 10. Repeat-run closeout evidence

The producer-generated R2_9_03 audit recorded:

repeat-run status = PENDING at the time of first write.

An unchanged second FINAL run was subsequently completed.

The authoritative producer and inputs were unchanged.

All four R2_9_03 output SHA256 values were byte-identical between FINAL #1
and FINAL #2.

External closeout conclusion:

repeat-run byte identity = PASS.


## 11. Scientific interpretation boundary

The three inference procedures remain distinct:

1. baseline:
   country × month two-way clustered covariance;

2. wild bootstrap:
   one-way wild clustering by country;

3. Driscoll–Kraay:
   covariance robust to cross-sectional and temporal dependence under the
   revised DK specification.

For B1, the coefficient direction is stable across horizons, while
statistical significance varies across inference procedures and horizons.

For B2 triple interactions, no horizon reaches the 5% level under all
procedures, and inference must remain procedure-specific.

No claim of identical statistical significance across the three procedures
is made.
