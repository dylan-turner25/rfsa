# rfsa 0.0.0.9001

* `fsaUpdatedBaseAcres` gains scenario `s1_bench`: s1 benchmarked to FSA's announced 2026 state totals of additional base. `calc_arc_plc_payments(base_acre_scenario =)` now defaults to `"s1_bench"` (was `"s1"`), which changes 2026+ payments when `updated_base_acres = TRUE`. National 2026 ARC+PLC moves little ($4.03B to $4.06B), but state and county payments shift substantially. Pass `base_acre_scenario = "s1"` to reproduce earlier results or ARPC White Paper 2026-03. Under `s1_bench` no additional base is dropped for lack of a 2026 panel row, so the dropped-acres warning no longer appears; HI and the territories get no additional base. s1 to s8 are unchanged.
* Replace `data(fsaCropAcreage)` with `get_fsa_crop_acreage()` for versioned, cached downloads of all-crop acreage. Covered-commodity datasets remain bundled.

