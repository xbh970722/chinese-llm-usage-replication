# Codebook of the pair data

One row per application x LLM x day pair: all 8,895,685 pairs of the estimation sample (464,295 listed), 3,490 applications, 187 LLMs, 19 April 2025 to 29 August 2026. Only the variables that the main table (Table 4) and the online appendix tables B.1 to B.10 (the robustness tables) use. Identifiers are numbers only; no application or LLM names are included.

Files: `pairs_part01.csv.gz` ... (gzipped CSV with a header line in every part; together one table). Rows are sorted by day, app, llm (this makes the files small); `code/engine.R` (`read_pairs()`) reads all parts and sorts them by llm, app, day as the estimation routine needs. A blank field is a missing value. Doubles are written with the shortest decimal that reads back to the same binary value.

Samples: Table 4, B.1 to B.3, B.7, B.9 and B.10 use all pairs; B.4 to B.6 the pairs with `in_d15 = 1`; B.8 the pairs with `in_lag = 1` (its outcome equation: the listed ones among them).

| # | variable | role | label (manuscript) | definition | type | non-missing | sum |
|---|---|---|---|---|---|---|---|
| 1 | `day` | identifier | Day | Day number: 1 = 19 April 2025, ..., 498 = 29 August 2026. | integer | 8,895,685 | 2322548079 |
| 2 | `month` | identifier | Month | Calendar month of the day, as YYYYMM (202504 to 202608). Month fixed effects (B.9 and B.10 use week and day fixed effects instead). | integer | 8,895,685 | 1801865377073 |
| 3 | `week` | identifier | Week | Week number, weeks running from Monday to Sunday: week = floor((day + 4) / 7) + 1, so week 1 = 19 and 20 April 2025 (a Saturday and a Sunday). Week fixed effects (B.9). | integer | 8,895,685 | 342050353 |
| 4 | `app` | identifier | Application | Application (numeric identifier only). Application fixed effects; one of the two clustering dimensions. | integer | 8,895,685 | 6940142299 |
| 5 | `llm` | identifier | LLM | LLM (numeric identifier only). The other clustering dimension. | integer | 8,895,685 | 1421374964 |
| 6 | `listed` | outcome | Listed | 1 = the application lists the LLM among its LLMs that day, so that the pair's usage is observed; 0 = not listed. | integer | 8,895,685 | 464295 |
| 7 | `lntok_lo` | outcome | LLM Usage, lower bound | ln(tokens) of a listed pair. Missing for a pair that is not listed: the pair is left-censored at lntok_hi. | double | 464,295 | 7018527.303 |
| 8 | `lntok_hi` | outcome | LLM Usage, upper bound | ln(tokens) of a listed pair (= lntok_lo). For a pair that is not listed: ln(tokens) of the application's last listed LLM that day, the most the pair can have used. The Tobit outcome of B.7 is lntok_lo for a listed pair and 0 otherwise. | double | 8,895,685 | 113166797.4 |
| 9 | `lgshare_lo` | outcome | LLM Usage (share), lower bound | For a listed pair: the logit ln(s / (1 - s)) of its share s of the application's tokens that day (all LLMs of the application's list, also LLMs not in these data, and its Others row), with s winsorized at the 1st and 99th percentiles (3.036901437e-05 and 0.989279387) of the share over the 448,860 listed pairs with a share between 0 and 1 (a share of 1 becomes the 99th percentile). Missing if not listed (B.1). | double | 464,295 | -1288073.535 |
| 10 | `lgshare_hi` | outcome | LLM Usage (share), upper bound | As lgshare_lo for a listed pair; for a pair not listed, the logit of the share of the application's last listed LLM that day, winsorized the same way (B.1). | double | 8,895,685 | -31016335.76 |
| 11 | `rank` | outcome | LLM Usage (rank) | Rank of the LLM in the application's list that day: 10 = most used, 9 = second, ..., 1 = tenth or lower; 0 = not listed (B.2, ordered logit). | integer | 8,895,685 | 3033488 |
| 12 | `lag0_tok` | lag | Lagged LLM Usage | The same pair's ln(tokens) on the calendar day before if the application listed the LLM that day; 0 if it did not, or if the pair has no row that day (B.3). | double | 8,895,685 | 6668505.279 |
| 13 | `in_lag` | sample | Day-before sample | 1 = the pair has a row of the same application and LLM on the calendar day before (and its application has a listed pair among such pairs): the sample of B.8 (7,770,045 pairs). | integer | 8,895,685 | 7770045 |
| 14 | `in_d15` | sample | 15-day sample | 1 = a pair of the sample of B.4 to B.6: the pairs whose LLM has a 15-day value of the instruments (not in its first 15 days from its entry day), then the applications with a listed pair among them (8,326,362 pairs). | integer | 8,895,685 | 8326362 |
| 15 | `china` | LLM | Chinese LLM | 1 = the LLM's maker is Chinese. | integer | 8,895,685 | 2860771 |
| 16 | `open` | LLM | Strategic Openness | 1 = the LLM's weights can be downloaded (open weights). | integer | 8,895,685 | 4830241 |
| 17 | `tech` | LLM | Technical Capability | Artificial Analysis Intelligence Index, z-score within the day: (score - the day's mean) / the day's standard deviation, computed in the LLM x day table (so an LLM with many pairs does not weigh more) over the day's reference group, the LLMs that at least one application lists that day and that have the score (8 to 152 LLMs a day, median 97). Per the data's build notes: the value of the day, else the most recent earlier value. | double | 8,895,685 | 456693.4685 |
| 18 | `elo` | LLM | Community Validation | LMArena text rating (overall), z-score within the day, made in the same daily form as tech (the data's build notes make the same daily forms for Elo: in the LLM x day table, over the LLMs that at least one application lists that day and that have a rating). | double | 8,895,685 | 56204.95967 |
| 19 | `lnprice` | LLM | Access Cost | ln(1 + US dollars per one million output tokens). | double | 8,895,685 | 9782179.542 |
| 20 | `iv_tech15` | instrument | Technical Capability, 15 days earlier | Instrument of B.4 to B.6: the LLM's own tech on day t - 15 (t = the pair's day) or, where the LLM has no row on day t - 15, on its last day before that; missing in the LLM's first 15 days from its entry day (its first day with tech, elo and price all present). | double | 8,361,429 | 391283.1163 |
| 21 | `iv_elo15` | instrument | Community Validation, 15 days earlier | As iv_tech15, for elo. | double | 8,361,429 | 79575.54359 |
| 22 | `iv_price15` | instrument | Access Cost, 15 days earlier | As iv_tech15, for lnprice. | double | 8,361,429 | 9124697.809 |
| 23 | `iv_open_own` | instrument | Openness of the maker's other LLMs | Instrument of B.4 to B.6: the share of open-weights LLMs among the maker's other LLMs that day; the LLM's own open weights (0 or 1) when its maker has no other LLM that day. | double | 8,895,685 | 4830174.667 |
| 24 | `lnappsize` | application | Application Size | ln(all tokens of the application that day). | double | 8,895,685 | 152348564.5 |
| 25 | `thr_share` | instrument | Last listed share (previous list) | Instrument of the selection equation of B.8: the share of the application's tokens that went to the last LLM of its most recent earlier list. Where the application has no earlier list (its first day in the data: 252,582 pairs), the list of the same day. B.8 uses it only where in_lag = 1; there the list is always that of the calendar day before (no pair of an application's first day has in_lag = 1). | double | 8,895,685 | 1814110.021 |
| 26 | `thr_lntok` | instrument | Last listed ln tokens (previous list) | Instrument of the selection equation of B.8: ln(tokens) of that LLM (the same list as thr_share). | double | 8,895,685 | 111871867.7 |
| 27 | `thr_nlist` | instrument | Length of the previous list | Instrument of the selection equation of B.8: the number of LLMs in that list (the same list as thr_share). | integer | 8,895,685 | 50946842 |
| 28 | `bizcust` | application | Organizational Clientele | 1 = the application serves business customers; 0 = no or unknown. | integer | 8,895,685 | 2590690 |
| 29 | `flatsub` | application | Recurring-revenue Commitment | 1 = the application sells a flat-rate subscription; 0 = no or unknown. | integer | 8,895,685 | 1723330 |
| 30 | `userpick` | application | Delegated Model Choice | 1 = the user chooses the LLM; 0 = no or unknown. | integer | 8,895,685 | 2501119 |
| 31 | `cndev` | application | Home-country Congruence | 1 = the application's developer is Chinese; 0 = not Chinese or unknown. | integer | 8,895,685 | 360016 |

The column sums let a user check a download: `Rscript code/check_data.R` reads all parts and compares the row count, the listed pairs and every column's non-missing count and sum with this table.

