# TASK-605 — Effective all-free hypergeometric comparison

`UnivariateML.HX1Hyper.all_free_comparison` proves that the output of
`allFreeProcedure` denotes the complete maximizing set of compatible
urns for every nonempty count sample. The procedure returns the saturated
set for constants, the two orientations of a population ray for mixed
binary samples, or a finite grid and the winning held-design slices. It
keeps every finite tie and every compatible affine tail tied at the winning
height. For \((0,1)\), the theorem gives exactly the urns
\((j,2j,1)\) and \((1,2j,j)\) for every positive integer \(j\), in the order
(marked count, population, draws).
[Lean implementation and joined theorem](../../lean/UnivariateML/Family/HX1Hyper.lean#L2376)

## Differences from the written procedure

- The large-design envelope applies uniformly in population. The
  underdispersed residual grid \(N<N_0\), \(s\ge S\) can therefore use
  \(N_0=0\). The retained slices cover every possible maximizer.
- The Poisson corner uses the same envelope and a term of the exponential
  series to bound its rate from above. The signed expansion then covers
  the entire interval \(0<r\le U\), including rates arbitrarily near zero.
  At equidispersion a quantitative bound on the quadratic coefficient
  supplies the neighborhood of the fitted rate.
- The held comparisons express the affine tables and prefix bounds
  existentially. This implementation uses the existing held score
  brackets, gives the offset band an explicit start, and checks each
  eligible row at one compatible representative beyond an integer
  polynomial root bound. Design symmetry provides the held-mark output
  from the same computation.
- The only comparisons involving a transcendental height are strict
  comparisons with the fitted Poisson height. The procedure implements
  them by rational refinement with proved termination. Finite urns,
  binomial faces, and slice heights compare by exact rational arithmetic,
  including equality.

These changes concern the proof and computation of the procedure. The
maximizing-set claim has the scope stated in the atlas.
[Written procedure](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free) ·
[Prior Lean coverage review](2026-11-28-atlas-coverage39-report.md#hypergeometric-procedure-and-the-remaining-cutoff-scope) ·
[Held comparison](../../lean/UnivariateML/Family/MC2HyperHeld.lean) ·
[Held score brackets](../../lean/UnivariateML/Family/Base7bHyperResidue.lean)

## Cutoff formulas

Write \(h\) for the sample size, \(A=\sum_i x_i\), \(M=\max_i x_i\),
\(\mu=A/h\), \(V=h^{-1}\sum_i(x_i-\mu)^2\), and \(s=\min(k,m)\). For
positive total count, let
\[
P=\left(\prod_i\frac{\mu^{x_i}}{x_i!}\right)e^{-A},
\qquad
F_d=\prod_i\binom d{x_i}(\mu/d)^{x_i}(1-\mu/d)^{d-x_i}
\quad(d\ge M).
\]
With \(E_j=\sum_{i=0}^j 1/i!\) and
\(R_0=\prod_i\mu^{x_i}/x_i!\), the rational Poisson brackets are
\[
 P_j^-=\frac{R_0}{(E_j+2/(j+1))^A},\qquad
 P_j^+=\frac{R_0}{E_j^A}.
\]
Lean proves \(0<P_j^-\le P\le P_j^+\) and
\((1-2A/(j+1))P_j^+\le P_j^-\). Every strict separation used by the
procedure consequently admits a finite rational test. The definitions use
`Nat.find` over decidable rational predicates for the first successful
precision or witness. Their runtime uses natural, integer and rational
arithmetic.

For \(0\le\ell<u\), define
\[
D(b,t,\ell,u)=\max\left\{b+1,\ 
               1+\left\lceil\frac{t b u}{u-\ell}\right\rceil\right\}.
\]
For \(N\ge D\), Bernoulli's inequality gives
\(\ell < u(1-tb/N)\le u(1-b/N)^t\).

### Underdispersion

Compute \(B_j=\max(\{0\}\cup\{F_d:M\le d\le j\})\). Take the first
\(j\) for which \(P_j^+<B_j\). The strict binomial witness from
`MC2Binomial.all_free_finite_comparison` and the explicit refinement
inequality prove that this search terminates. The cutoffs and best face are
\[
 S=D(A,3A,P_j^+,B_j),\qquad N_0=0,\qquad
 F=\max\{F_d:M\le d<S\}.
\]

The urn bound for \(s\ge S\) is \(P/(1-A/S)^{3A}<B_j\). An independent
bound on the binomial profile excludes \(d\ge S\) from the best face scan.
Since the fitted binomial face is reachable, every winning urn has
\(s<S\). [Binomial comparison](../../lean/UnivariateML/Family/MC2Binomial.lean) ·
[Large-design envelope argument](../../lean/UnivariateML/Family/Base7bHyper.lean)

### At or above Poisson dispersion

For the growing corner set
\[
\begin{aligned}
 U&=\max\{A+1,\ 1+4\cdot8^A(A+1)!/P_0^-\},\\
 R&=(1+U)U^3,\qquad B=(1+U)U^2+R,\qquad
 \varepsilon=\mu^2/(192U^2),\qquad \delta=V-\mu,\\
 T&=\max\left\{4U,\,2,\,
     \begin{cases}
       8B/\delta,&\delta>0,\\
       \max\{8B/\varepsilon^2,96R/\mu^2\},&\delta=0
     \end{cases}\right\},\\
 S_{\rm P}&=\max\{2A,\ 1+\lceil T\rceil\}.
\end{aligned}
\]
If \(s\ge2A\) and an urn has likelihood at least \(P\), the envelope
with depletion factor \(1/2\) gives
\(r=km/N\le4\cdot8^A(A+1)!/P_0^-\le U\).
For \(s\ge S_{\rm P}\), \(w=1/k+1/m\le2/S_{\rm P}\), so \(rw<1/2\).
With \(\delta>0\), the remainder after the first-order term is bounded
above by \(Bw^2\) and \(Bw<\delta/4\). With \(\delta=0\) and
\(|r-\mu|>\varepsilon\), the same bound uses \(Bw<\varepsilon^2/4\).
Within the neighborhood the normalized quadratic coefficient is at most
\(-\mu^2/12+8U^2|r-\mu|\le-\mu^2/24\) and the normalized cubic remainder
is bounded by \(Rw<\mu^2/48\). The resulting strict log deficit excludes
the whole growing corner.
[Log expansion](../../lean/UnivariateML/Family/MC2HyperExpansion.lean) ·
[Equidispersion coefficient and Poisson tie exclusion](../../lean/UnivariateML/Family/D6HyperPoisson.lean)

Let \(P_L=P_j^-\) at the first \(j\) for which
\(\max(\{0\}\cup\{F_d:M\le d<S_{\rm P}\})<P_j^-\). Every such finite
binomial face has a strict deficit from \(P\), so the common rational
lower bound exists. The population cutoff is
\[
 C=\max_{M\le d<S_{\rm P}}D(d,hd,F_d,P_L),
\]
with maximum zero for an empty index set. A fixed-design likelihood at
\(N>d\) is at most \(F_d/(1-d/N)^{hd}\), which is strictly below \(P_L\)
at its cutoff. Consequently every urn with likelihood at least \(P\)
has \(N<C\). Compare the largest rational grid height with \(P\). A
strict winner retains all grid co-winners. If the grid falls below \(P\),
the maximizing set is empty. The no-tie theorem and positivity of \(P\)
cover both a positive grid height and the empty grid's zero seed.

## Slice computation and assembly

For each \(M\le d<S\) in the underdispersed branch, set \(q=hd\) and use
the offset band \(|e|\le q(d+3)\). For the affine relation \(qm=AN+e\),
the polynomial for the sign of \(L-F_d\) clears the positive denominator.
Its numerator factors are \(AN+e-qj\) for \(0\le j<x_i\) and
\((q-A)N-e-qj\) for \(0\le j<d-x_i\), for every observation.
Its denominator factors are \(qN-qj\) for \(0\le j<d\), repeated for
each observation. Write \(\mathcal L(\mathcal P)=\prod_{aN+b\in\mathcal P}(|a|+|b|)\)
for the product over a factor list with multiplicities. The coefficient
bound used for offset \(e\) is
\[
 E_e=F_d.\mathrm{den}\left(\prod_i\binom d{x_i}\right)\mathcal L(\mathcal P_{\rm num})
      +|F_d.\mathrm{num}|\mathcal L(\mathcal P_{\rm den}).
\]
Every nonzero integer leading coefficient has magnitude at least one.
Cauchy's bound keeps roots below \(E_e+2\) on the positive axis. The common
slice prefix ends at
\[
 B_d=\max\left\{q(2d+4)+1,\ 
       \max_{|e|\le q(d+3)}\max\{E_e+2,qd+|e|+1\}\right\}.
\]
The first term makes the score brackets apply. The other terms control
the polynomial sign and make the chosen ray representatives compatible.
For every feasible residue \(0\le j<q\) with \(q\mid Aj+e\), the procedure
evaluates the urn at \(N=qB_d+j\) and \(m=(AN+e)/q\).

The largest height \(H_d\) seen in the prefix \(N<B_d\) and at those
representatives decides the slice. If \(H_d>F_d\), scan
\(N<D(d,hd,F_d,H_d)\) for all finite co-winners and record their rational
height. Otherwise the height is \(F_d\), and the slice output contains all
prefix equalities and the compatible tails whose representative equals
\(F_d\). The all-free result compares \(F\) and the finitely many rational
slice heights and retains each slice at that height, with both label
orientations. The denoted set counts each urn once even when both
orientations agree.

Constants at \(c>0\) give \(k=c,m=N\) or \(m=c,k=N\). For \(c=0\), either
design count can vanish. For mixed binary data with \(z\) zeros and \(o\)
ones, the relation for \(k=1\) is \(m(z+o)=oN\), together with its design
swap. [Saturation and mixed binary rays](../../lean/UnivariateML/Family/Base7bHyperBinary.lean)

## Public Lean statements

The declarations are in `UnivariateML.HX1Hyper`.

```lean
theorem under_cutoffs {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : varianceQ x < meanQ x) :
    let S := underDesignCutoff hh x hx hv
    let F := underFaceHeight hh x hx hv
    (∃ d ∈ BinomialSize.feasible x, d < S ∧ F = faceQ x d ∧
      ∀ j ∈ BinomialSize.feasible x, faceQ x j ≤ F) ∧
    ∀ K N k, (∀ i, Compatible K N k (x i)) → S ≤ min K k →
      underPopulationCutoff x ≤ N → likelihood K N k x < (F : ℝ)
```

```lean
theorem poisson_cutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : meanQ x ≤ varianceQ x) :
    ∀ K N k, (∀ i, Compatible K N k (x i)) → poissonPopulationCutoff hh x hx hv ≤ N →
      likelihood K N k x < poisson x
```

```lean
theorem winner_bounds {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (hx : 0 < ∑ i, x i)
    {p : Urn} (hp : p ∈ domain x) (hm : IsMaxOn (height x) (domain x) p) :
    (∀ hv : varianceQ x < meanQ x,
      min p.1 p.2.2 < underDesignCutoff hh x hx hv ∨ p.2.1 < underPopulationCutoff x) ∧
    (∀ hv : meanQ x ≤ varianceQ x, p.2.1 < poissonPopulationCutoff hh x hx hv)
```

```lean
theorem all_free_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (allFreeProcedure hh x).denotes x = {p ∈ domain x | IsMaxOn (height x) (domain x) p} ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let W := (allFreeProcedure (by decide : 0 < 2) y).denotes y
     W = {p ∈ domain y | (p.2.2 = 1 ∧ 2 * p.1 = p.2.1) ∨
       (p.1 = 1 ∧ 2 * p.2.2 = p.2.1)} ∧
     ∀ d > 0, (d, 2 * d, 1) ∈ W ∧ (1, 2 * d, d) ∈ W)
```

## Verification and remaining work

The workstation passed the direct Lean check under the single-slot wrapper.
The final `lake build` with the temporary root import completed successfully
with **9,332 jobs**. The new module built without warnings. After the import
was removed, `git diff --exit-code dev/lean/UnivariateML.lean` exited zero.
The atlas checker also exited zero with four `hyper`, `all free` rows.
Their coverage fields are empty for coordinator review.
[Lean map rows](../../research/existence-atlas/lean-map.d/lean-hyper-eff.csv)

The formal targets are closed. The coordinator can add the permanent root
import and review the coverage grades. The bounds are deliberately
conservative and establish termination. The job did not benchmark their
runtime or change the fitter.
