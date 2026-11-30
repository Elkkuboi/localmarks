# localmarks 0.0.0.9000

* First version. `lmk_neighbourhoods()` finds the neighbours of the reference
  points and `lmk_indices()` computes sums and statistics of their marks.
* `lmk_set_weights()` weights the neighbours by distance and
  `lmk_cut_by_zone()` keeps only the neighbours in the same zone.
* `lmk_donut()` tests whether a reference point lies in a gap of the pattern.
* `lmk_holes()` groups the hole points of `lmk_donut()` into numbered holes.
* `lmk_indices()` gives the conditional Gini coefficient of each `value`
  column when the points are their own reference points.
