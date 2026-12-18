## Submission

This is a new submission.

## R CMD check results

0 errors | 0 warnings | 0 notes (local, R 4.6.1, macOS)

* Possibly misspelled words in DESCRIPTION: "Coxcombs", "coxcombs",
  "Kubelka", "Munk", "backruns" are correct. Coxcomb is Nightingale's own
  name for the polar area diagram. Kubelka-Munk is a pigment-mixing theory.
  Backruns are a watercolor effect.

## Notes for reviewers

* `paper()` starts a new base-graphics plot, like `plot.new()`, and sets
  zero margins that must stay in place while the user paints on it. It
  returns the previous settings in the canvas (`canvas$oldpar`), and the
  examples restore them. Self-contained drawing functions
  (`nightingale_wash()`) restore `par()` on exit.
* Functions with a `seed` argument restore the user's `.Random.seed`
  afterwards.
