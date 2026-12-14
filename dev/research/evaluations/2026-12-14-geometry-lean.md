# Lean sources for Hellinger geometry and binary tests

14 December 2026 · Source audit only. The links below pin the checked
upstream files. No dependency change, compilation or certification of
upstream proofs was performed.

**Recommendation.** Use `ProbabilityTheory.sqHellinger` from Statlib as
the reference definition when planning Lean statements. A revision of
Statlib matches both of our pins. The first useful formalization would
connect that definition to our density calculations for **moving support**.
There is no need to start a second general library of divergences.

## Which library fits?

Our [toolchain](../../lean/lean-toolchain) is Lean 4.36.0 and our
[manifest](../../lean/lake-manifest.json) pins Mathlib at `fc4f59e5`.
The [old testing-lower-bounds project](https://github.com/RemyDegenne/testing-lower-bounds/blob/6c303c98977be5a81e5a659823d83038d48a9a04/README.md)
directs users to Statlib. Its [4.36 revision](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/lean-toolchain)
at `754d4693e16718e9f26e8535c37d1df82fbda5a7` pins the **same Mathlib
commit** in its [Lake configuration](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/lakefile.toml).
Statlib is [Apache-2.0](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/LICENSE). The
[newer snapshot](https://github.com/stat-lib/statlib/blob/8c95743db43600d829d675bf3f8675be65e1ef10/lean-toolchain)
checked here uses 4.37.0-rc1. Use the matching revision for a future
isolated import test. Check the [resolved dependencies](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/lake-manifest.json)
as well, particularly `subverso`, requested from `main` by Statlib.
A matching pin alone does not prove compatibility with our vendored code.

The pinned [Mathlib import index](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib.lean) has
[total variation](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/MeasureTheory/Measure/TotalVariation/Basic.lean#L120-L161),
[KL data processing](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/InformationTheory/KullbackLeibler/DataProcessing.lean#L158-L189)
and [product integration](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/MeasureTheory/Integral/Pi.lean#L109-L127),
including `MeasureTheory.integral_fintype_prod_eq_pow`.
I found no dedicated Hellinger module there. Mathlib is
[Apache-2.0](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/LICENSE).

## Import probe for the matching revision

Start with these module names from the
[Statlib import index](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib.lean).
This is a proposed probe for an isolated build.

```lean
import Statlib.Divergence.Hellinger.Basic
import Statlib.Divergence.Hellinger.TotalVariation
import Statlib.Divergence.Hellinger.Renyi
import Statlib.Divergence.Renyi.Prod
import Statlib.Testing.Binary
import Statlib.Testing.Hellinger

open ProbabilityTheory
#check sqHellinger
#check one_sub_toReal_sqHellinger
#print axioms ProbabilityTheory.one_sub_toReal_sqHellinger
```

## Exact statements to reuse

For probability measures $P,Q$ let $p,q$ be densities against any common
σ-finite dominator. We use
$$
 H^2(P,Q)=\tfrac12\int(\sqrt p-\sqrt q)^2,\quad
 A(P,Q)=1-H^2(P,Q),\quad V(P,Q)=\sup_E|P(E)-Q(E)|.
$$

* [Statlib Hellinger basics](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Hellinger/Basic.lean#L552-L645)
  defines `sqHellinger` in `ℝ≥0∞`. Use `sqHellinger_ne_top` before
  passing to real values. For probabilities `one_sub_toReal_sqHellinger`
  gives $A=\int\sqrt{dP_{\rm ac}/dQ}\,dQ$ without a domination
  hypothesis. In contrast, `sqHellinger_eq_ofReal_integral_of_ac`
  requires $P\ll Q$. Dropping singular mass from the squared difference
  integral would give a wrong answer for moving endpoints.
* [General f-divergence](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/FDiv/Basic.lean#L188-L203)
  includes `fDiv_eq_lintegral_mixtureFun` with reference $P+Q$,
  retaining the singular component. [Hellinger data processing](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Hellinger/Basic.lean#L327-L330)
  gives `hellingerDiv_comp_right_le` for a common Markov kernel.
  Apply at order $1/2$ and divide by two for $H^2$.
* [TV comparisons](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Hellinger/TotalVariation.lean#L85-L202)
  give $H^2\le V\le\sqrt{H^2(2-H^2)}$. Mathlib's `tvDist` is
  $2V$. The [product bounds](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Hellinger/Prod.lean#L36-L75)
  already control the sum of optimal testing errors via Rényi divergence.
* For the exact identity $A(P^n,Q^n)=A(P,Q)^n$ combine
  [`renyiDiv_pi_const`](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Renyi/Prod.lean#L147-L163)
  with [`exp_neg_toReal_renyiDiv_inv_two_div_two`](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Divergence/Hellinger/Renyi.lean#L45-L82)
  on nonsingular pairs, using `Measure.not_mutuallySingular_pi`.
  Handle $n=0$ and mutually singular pairs separately. In the latter
  case the real projection of infinite Rényi divergence is zero.
  This is a suggested wrapper proof.
* [Binary risk](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Testing/Binary.lean#L287-L318) gives
  `bayesBinaryRisk_eq_iInf_measurableSet` and overlap formulas.
  [Testing with Hellinger](https://github.com/stat-lib/statlib/blob/754d4693e16718e9f26e8535c37d1df82fbda5a7/Statlib/Testing/Hellinger.lean#L78-L85)
  gives $A\le\sqrt{P(E)}+\sqrt{Q(E^c)}$.
  A test with exponential error bounds **uniformly over two separated
  metric balls** still needs a separate argument.

## Two other useful developments

[StatLean](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/lean-toolchain) at `b972a081`
([Apache-2.0](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/LICENSE), Lean 4.35.0) defines
[`StatLean.Minimaxity.sqHellinger`](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/StatLean/Minimaxity/ForMathlib/HellingerDivergence.lean#L72-L84)
as **twice** our $H^2$. Its [`sqHellWith_transfer`](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/StatLean/Minimaxity/ForMathlib/HellingerDivergence.lean#L127-L153)
proves change of dominating measure using the RN chain rule. It is
private, so use it as a proof reference. The same file proves
`sqHellinger_pi_le_nsmul`. Its [functional minimax theorem](https://github.com/StatLean/Stat-Lean/blob/b972a0814e305fc132179660e3b2f9f1bfaf5b92/StatLean/Minimaxity/LeCam/Functional.lean#L209-L238)
uses a Hellinger modulus, a Markov kernel for the iid experiment
and an increasing lower semicontinuous loss. Convert the radius
by $\sqrt 2$ when comparing conventions.

[Kaji's lean-hellinger](https://github.com/kajitetsuya/lean-hellinger/blob/0fd41d0e04a4f1ecfdaad0ab78a542b1ba558d98/lean-toolchain) at `0fd41d0e`
([Apache-2.0](https://github.com/kajitetsuya/lean-hellinger/blob/0fd41d0e04a4f1ecfdaad0ab78a542b1ba558d98/LICENSE), Lean 4.35.0) likewise uses
[`hellingerSq`](https://github.com/kajitetsuya/lean-hellinger/blob/0fd41d0e04a4f1ecfdaad0ab78a542b1ba558d98/Hellinger/Definitions.lean#L27-L42) equal to $2H^2$.
It is particularly relevant for Bernstein bracketing. The
[maximal inequality](https://github.com/kajitetsuya/lean-hellinger/blob/0fd41d0e04a4f1ecfdaad0ab78a542b1ba558d98/Hellinger/VdW/Main.lean#L614-L623)
`Hellinger.MLE.External.vdw_2_14_18_prime` proves the
[stated bound](https://github.com/kajitetsuya/lean-hellinger/blob/0fd41d0e04a4f1ecfdaad0ab78a542b1ba558d98/Hellinger/MLE/External.lean) with constant 80.
Metric covers alone do not verify its bracketing hypotheses.

## What we should prove ourselves

1. Demonstrate the narrow Statlib imports above in an isolated checkout.
   Test a density identity for arbitrary $P,Q\ll\lambda$, including
   disjoint and partially overlapping supports. Target
   `2 * (sqHellinger P Q).toReal` equal to the squared $L^2(\lambda)$
   distance between the roots. The common reference $P+Q$ and the
   change of reference above give a route. For triangle inequalities
   use $P+Q+R$ for all three laws.
2. Connect the result to [our cusp lower bound](../../lean/Asymptotics/Families/CuspHellinger.lean#L103-L116)
   and [upper bound](../../lean/Asymptotics/Families/CuspHellingerUpper.lean#L38-L53),
   both on the $2H^2$ scale. [Existing strict separation](../../lean/Asymptotics/Families/LocalRootExtended.lean#L20-L28)
   permits lost mass, but gives no uniform modulus.
3. Prioritize uniform, two-sided moving-endpoint comparisons with
   drifting exponent and nuisance compensation. These supply the
   model-specific metric balls needed for rates and testing. None of
   the generic product or testing bounds above establishes uniform
   confidence coverage alone.
