Reference material used only by the tests.

- `verisense_count_steps_shimmer.R`: original Verisense script (MIT), as
  distributed in GGIR's `user-scripts`.
- `oak_forest_cadence.csv`: cadence per second (Hz) returned by
  `forest.oak.base.find_walking()` (beiwe-forest 1.0 from PyPI, ssqueezepy
  0.6.6, scipy 1.18) for three synthetic recordings generated in the tests
  with `make_walking(180, bouts, ...)`: columns `s1` (cadence 110, amp 0.6,
  noise 0.02, seed 1), `s2` (90, 0.4, 0.05, seed 2) and `s5` (100, 0.5, 0.3,
  seed 5), with bouts 5-35, 50-58 and 100-170 s at 10 Hz; input was the
  vector magnitude minus 1 g.
