# Data audit amendment before estimation — 2026-09-15

The original MIR A2A.A aggregate has suppressed observations. Replace it with the continuous official composite cost-of-borrowing indicator MIR.M.GR.B.A2I.AM.R.A.2240.EUR.N, already present in the frozen download. No values are interpolated. The spread is this indicator minus three-month Euribor, not a pure bank lending margin.

Use K=6 for neighbor deletion because deleting entire adjacent blocks with K=4 leaves too little Greek training data. Retain K=4 as an explicit feasibility comparison. All other methods retain K=4 by default. Unequal blocks differ by at most one observation; no remainder observations are discarded.

Add an unpurged random-CF diagnostic and a synthetic stationary PLR experiment to compare bias and coverage where truth is known. Random CF intentionally violates the temporal protection of the main method and is clearly labelled. The synthetic experiment is a new diagnostic, not the paper's SVAR replication. Capital numerator and RWA contributions are measured from independent official level series; the published ratio agrees with their ratio within rounding.

Any later bug corrections must be described as implementation corrections, not a change selected by results. Main conclusions use the originally specified model, including unsuccessful sensitivity cells. Inference is pointwise and approximate. Policy summary uses an ECB-style question/findings/implications structure, with no ECB authorship or endorsement implied.
