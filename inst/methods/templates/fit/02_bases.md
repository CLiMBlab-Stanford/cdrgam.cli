---
section: Basis functions
context_version: 1
requires: [window, window_present, history, history_present, lag_basis, lag_basis_present, time_basis, time_basis_present, predictor_basis, predictor_basis_present, predictor_basis_varies]
---
{{#window_present}}
Unless a term specified its own window, IRFs spanned lags from {{window}} in
the time units of the data.
{{/window_present}}
{{#history_present}}
Unless a term specified otherwise, each response's history was limited to
{{history}} of its series within the window, including any impulse at the
response time.
{{/history_present}}
{{#lag_basis_present}}
Unless a term specified otherwise, the lag dimension of each IRF used
{{lag_basis}}.
{{/lag_basis_present}}
{{#time_basis_present}}
IRFs that varied with response time used {{time_basis}} for that dimension.
{{/time_basis_present}}
{{#predictor_basis_present}}
Unless a term specified otherwise, predictors entered IRFs nonlinearly through
{{predictor_basis}}.
{{/predictor_basis_present}}
{{^predictor_basis_present}}{{^predictor_basis_varies}}
Unless a term specified otherwise, predictors entered IRFs linearly.
{{/predictor_basis_varies}}{{/predictor_basis_present}}
