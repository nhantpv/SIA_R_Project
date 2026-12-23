# Hypotheses, fixed before opening the 2025 data

Written: 23 December 2026. Q2 2026 (April-June) was already explored, so it only
GENERATES hypotheses. 2025 and earlier years were not opened: they TEST them.

| # | Hypothesis | Test | Rejected if |
|---|---|---|---|
| H1 | The red alert matters more than temperature | Temperature-only model vs temperature + alert level, on unseen episodes. Matched pair: 19 Jul 2022 (40.5 C, orange) vs 24 Jun 2026 (40.6 C, red) | 19 Jul 2022 also drops by about 14%, or the alert term does not improve prediction |
| H2 | Train cancellations add to the loss | SNCF vs metro, hot days without red alert vs red-alert days | The SNCF - metro gap does not widen |
| H3 | Older riders (Amethyste) react early, before the red alert | Amethyste vs Navigo on hot days without red alert | 95% CI of the gap includes 0 in 2025 |
| H4 | People who can work from home stay home | Station drop vs share of managers and income (Insee), controlling for network and distance to Paris | Coefficient CI includes 0 |
| H5 | Stations with cooled metro lines lose fewer riders | Stations served only by lines 1, 2, 5, 9, 11, 14 vs other metro stations | CI of the difference includes 0 |
| H6 | The 5.10 EUR anti-pollution pass brings extra riders | Short tickets + other tickets, pass days vs normal days | The total does not rise |

Rules
- Hot day: Tmax >= 30 C at Paris-Montsouris. Cool day: Tmax < 28 C. Days between are left out.
- Weekdays only. Public holidays, bridge days and strike days are left out.
- Normal level: same station, ticket and weekday, cool days of the SAME year.
- 95% confidence intervals; Holm correction across groups; Newey-West errors within a year,
  clustering by heat episode when years are pooled.
- Wording: "goes with", never "causes". Alert, cancellations and school closures came together.
- Window (added 23 Dec 2026, before opening 2025): from the first Monday after the spring school holidays to the day before the summer holidays. 2026: 4 May to 30 June (last day published).
