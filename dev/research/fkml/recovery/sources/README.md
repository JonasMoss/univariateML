# FKML proof archive for #114

The 64 files ending in `.lean.txt` here preserve text for 30 of the
30 staged Pivot modules and 34 earlier modules. Some are excerpts.
They belong under `dev/lean/Asymptotics/Families/` in the original
checkout. **None of these copies has been rechecked by Lean.** They
remain outside the active build. The [handoff](../README.md) gives the
last known commits and the recovery order.

## Provenance

Most files were transcribed from earlier source edits and file views,
including replay of subsequent fixes or generator substitutions where
available. They can differ from the final checkout. The local Git
objects and index, if recovered, take precedence over every file here.

- **Known excerpts** include `FKMLShiftClose`, `FKMLShiftLeft`, `FKMLShiftRight`, `FKMLSlowSlice`, `FKMLSlowWindow`, `FKMLStretchReference`, `FKMLPivotPenalty`, `FKMLPivotPath`, `FKMLPivotCost`, `FKMLBothLeft`.
- `FKMLPivotData` combines a file excerpt with the later comparison
  signature. An earlier version also required a bound on the minimum
  in `pivotCompare`. Both `pivot_compare` and `pivot_close_of_compare`
  use the shorter signature. The separate `pivotClose` still uses that bound.
- `FKMLPivotLimit` reconstructs the three theorem statements and proof
  calls. In particular `pivot_bound` takes the pointwise inequality,
  supplied by `pivot_point` and `pivot_left` for each clearance ratio.
- `FKMLSlowInfo` fills one truncated binder from the matching proof branch.
  The two surviving readings of `FKMLShiftPenalty` differ in the order
  of two `log_at_zero` rewrites. This copy uses the full reading.
- The short Shift and Slow excerpts cover ShiftLeft lines 1–165,
  ShiftRight 145–186, ShiftClose 1–87 and 104–125, SlowSlice 1–62 and
  SlowWindow 27–56. StretchReference stops at line 56.
- The PivotCost excerpt stops at line 60, inside `pivot_net_bound`.
  PivotPenalty combines several excerpts from the log-density formula,
  the location charge and the proof of `pivot_penalty`.
- PivotPath combines an interim draft with later excerpts. Its early
  `pivot_inner` also appears in PivotInfo. Inspect that overlap before
  integrating the sources. BothLeft stops inside a proof after 50 lines.

## Module inventory

Combine `FKML`, the group name and a suffix to get the module name.
The linked suffixes point to the archive. The final column lists
known gaps, excluding `FKMLMixedScore` and `FKMLMixedRecords` already on
the published baseline. The inventory of older modules is incomplete.
The [Pivot import block](pivot-imports.txt) records all 30 staged names
in order.

| Group | Available text | Known missing suffixes |
|---|---|---|
| Mixed | — | Curvature, Drift, Global, Held, HeldBound, HeldFast, HeldPole, HeldScale, Joint, Location, Optimizer, Peak, Recovery, Residual, Scale, ScaleInfo, ScaleJoint, ScalePeak, Stationary |
| Scale | — | Far, Increment, Linear, Only, UnboundedError, UnboundedInfo, UnboundedJoint, UnboundedPeak |
| Shift | [Bridge](FKMLShiftBridge.lean.txt), [Close](FKMLShiftClose.lean.txt), [Compare](FKMLShiftCompare.lean.txt), [Growth](FKMLShiftGrowth.lean.txt), [Left](FKMLShiftLeft.lean.txt), [Penalty](FKMLShiftPenalty.lean.txt), [Right](FKMLShiftRight.lean.txt), [Slope](FKMLShiftSlope.lean.txt), [Stationary](FKMLShiftStationary.lean.txt), [Weak](FKMLShiftWeak.lean.txt) | Basic, Bound, Charge, Core, Data, Limit, Near, Point, Reference, Sum, Trial |
| Stretch | [Close](FKMLStretchClose.lean.txt), [Compare](FKMLStretchCompare.lean.txt), [Data](FKMLStretchData.lean.txt), [Growth](FKMLStretchGrowth.lean.txt), [Peak](FKMLStretchPeak.lean.txt), [Reference](FKMLStretchReference.lean.txt), [Stationary](FKMLStretchStationary.lean.txt), [Trial](FKMLStretchTrial.lean.txt) | Basic, Core, Cost, Left, Limit, Log, Point, Sum |
| Both | [Basic](FKMLBothBasic.lean.txt), [Data](FKMLBothData.lean.txt), [Slope](FKMLBothSlope.lean.txt), [Penalty](FKMLBothPenalty.lean.txt), [Reference](FKMLBothReference.lean.txt), [Stationary](FKMLBothStationary.lean.txt), [Left](FKMLBothLeft.lean.txt), [Trial](FKMLBothTrial.lean.txt), [Close](FKMLBothClose.lean.txt), [Compare](FKMLBothCompare.lean.txt) | Growth, Core, Near, Point, Sum, Peak, Limit |
| Fast | [Derivative](FKMLFastDerivative.lean.txt) | Compact, Far, Limit, Near, Path |
| Slow | [Core](FKMLSlowCore.lean.txt), [Info](FKMLSlowInfo.lean.txt), [Normal](FKMLSlowNormal.lean.txt), [Slice](FKMLSlowSlice.lean.txt), [Window](FKMLSlowWindow.lean.txt) | Limit, Residual, Tails |
| Pivot | [Basic](FKMLPivotBasic.lean.txt), [Weak](FKMLPivotWeak.lean.txt), [Variance](FKMLPivotVariance.lean.txt), [WeakLimit](FKMLPivotWeakLimit.lean.txt), [Net](FKMLPivotNet.lean.txt), [Data](FKMLPivotData.lean.txt), [InfoFlux](FKMLPivotInfoFlux.lean.txt), [InfoLeft](FKMLPivotInfoLeft.lean.txt), [InfoRight](FKMLPivotInfoRight.lean.txt), [Info](FKMLPivotInfo.lean.txt), [Core](FKMLPivotCore.lean.txt), [Cost](FKMLPivotCost.lean.txt), [Path](FKMLPivotPath.lean.txt), [Penalty](FKMLPivotPenalty.lean.txt), [LeftCalc](FKMLPivotLeftCalc.lean.txt), [LeftLimit](FKMLPivotLeftLimit.lean.txt), [LeftPath](FKMLPivotLeftPath.lean.txt), [Left](FKMLPivotLeft.lean.txt), [PointBasic](FKMLPivotPointBasic.lean.txt), [Point](FKMLPivotPoint.lean.txt), [Reference](FKMLPivotReference.lean.txt), [Sum](FKMLPivotSum.lean.txt), [Peak](FKMLPivotPeak.lean.txt), [Stationary](FKMLPivotStationary.lean.txt), [Growth](FKMLPivotGrowth.lean.txt), [Trial](FKMLPivotTrial.lean.txt), [Close](FKMLPivotClose.lean.txt), [Compare](FKMLPivotCompare.lean.txt), [Nuisance](FKMLPivotNuisance.lean.txt), [Limit](FKMLPivotLimit.lean.txt) | — |
