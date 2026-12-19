module

public import Asymptotics.Endpoint.GEVCompare
public import Asymptotics.Endpoint.GEVConcavity

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Sup norm in the three mixed-rate coordinates, before the physical-scale
delta transformation. -/
@[expose] noncomputable def mixedNorm (r N : ℝ) (p : Param) : ℝ :=
  max (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|))

theorem mixedNorm_smul {r N t : ℝ} (ht : 0 ≤ t) (p : Param) :
    mixedNorm r N (t • p) = t*mixedNorm r N p := by
  change max (r*|t*p.1|) (max (N*|t*p.2.1|) (N*|t*p.2.2|)) = _
  simp only [abs_mul,abs_of_nonneg ht]
  unfold mixedNorm
  rw [mul_max_of_nonneg _ _ ht,mul_max_of_nonneg _ _ ht]
  congr 1 <;> try ring

theorem mixedNorm_coords {r N : ℝ} (p : Param) :
    r*|p.1| ≤ mixedNorm r N p ∧ N*|p.2.1| ≤ mixedNorm r N p ∧ N*|p.2.2| ≤ mixedNorm r N p :=
  ⟨le_max_left _ _,(le_max_left _ _).trans (le_max_right _ _),(le_max_right _ _).trans (le_max_right _ _)⟩

/-- Mixed-rate localization around a feasible hybrid oracle, given a lower
bound `r^2/L` on the endpoint curvature mass at every feasible point within
`ε/r` of the oracle endpoint. The hypotheses are deterministic bounds on the
sample likelihood, not asymptotic axioms. The small residual is measured on
the reciprocal-edge/root-n scales. -/
theorem hybrid_localization_of {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c ε η L : ℝ} (hr : 0 < r) (hc : 0 < c) (hε : 0 < ε) (hL1 : 1 ≤ L)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hmass : ∀ q ∈ K, r*(q.1-h.1) ≤ ε → r^2/L ≤ ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)
    (hscore : ∀ p : Param, |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*L)) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  have hL : 0 < L := zero_lt_one.trans_le hL1
  let κ := c*ε^2/L
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hQ : r^2/L ≤ Q := by
      apply hmass q hq
      have hu' : u*p.1 ≤ |p.1| := by
        calc
          _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
          _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
      have hmul := mul_le_mul_of_nonneg_left hu' hr.le
      change r*(h.1+u*p.1-h.1) ≤ ε
      nlinarith only [hcoords.1,hmul]
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore p
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']

/-- Mixed-rate localization around a feasible hybrid oracle when some
observation lies within `R/r` of the oracle endpoint. -/
theorem hybrid_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hmin : ∃ j < n, r*(h.1+d j) ≤ R)
    (hscore : ∀ p : Param, |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 ((R+ε)^2))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  obtain ⟨j,hj,hjR⟩ := hmin
  refine hybrid_localization_of hn d K hK hfeas (L := max 1 ((R+ε)^2)) hr hc hε (le_max_left _ _)
    h η0 hh hm hmax hcurv ?_ hscore hsmall
  intro q hq hq1
  have hjpos : 0 < q.1+d j := (hfeas q hq).2 j hj
  have hgap : r*(q.1+d j) ≤ R+ε := by nlinarith only [hjR,hq1]
  have hInv : r/(R+ε) ≤ (q.1+d j)⁻¹ := by
    rw [← one_div]
    exact (div_le_div_iff₀ (by positivity : 0 < R+ε) hjpos).mpr (by simpa using hgap)
  have hQj : ((q.1+d j)⁻¹)^2 ≤ ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
    Finset.single_le_sum (f:=fun i ↦ ((q.1+d i)⁻¹)^2) (fun i _ ↦ sq_nonneg _) (Finset.mem_range.mpr hj)
  have hh := pow_le_pow_left₀ (show 0 ≤ r/(R+ε) by positivity) hInv 2
  rw [div_pow] at hh
  exact (div_le_div_of_nonneg_left (sq_nonneg r) (by positivity) (le_max_right _ _)).trans (hh.trans hQj)

/-- Algebra of the scaled hybrid residual. -/
theorem scaled_hybrid_bound {n : ℕ} (hn : 0 < n) {r L K : ℝ}
    (hr : 0 < r) (hL : 0 ≤ L) (hK : 0 ≤ K)
    (b w β : ℝ) (p : Param)
    (hb : r*|b| ≤ K) (hw : Real.sqrt (n:ℝ)*|w| ≤ K)
    (hβ : Real.sqrt (n:ℝ)*|β| ≤ K) :
    L*(n:ℝ)*(|p.1| *(|w|+|β|)+|b| *(|p.2.1|+|p.2.2|)) ≤
      (4*L*K*(Real.sqrt (n:ℝ)/r))*mixedNorm r (Real.sqrt n) p := by
  let N := Real.sqrt (n:ℝ)
  let M := mixedNorm r N p
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  obtain ⟨hx,hy,hz⟩ := mixedNorm_coords (r:=r) (N:=N) p
  have hM : 0 ≤ M := (mul_nonneg hr.le (abs_nonneg p.1)).trans hx
  have he1 := mul_le_mul hx hw (by positivity : 0 ≤ N*|w|) hM
  have he2 := mul_le_mul hx hβ (by positivity : 0 ≤ N*|β|) hM
  have he3 := mul_le_mul hb hy (by positivity : 0 ≤ N*|p.2.1|) hK
  have he4 := mul_le_mul hb hz (by positivity : 0 ≤ N*|p.2.2|) hK
  have hsum : (r*N)*(|p.1| *(|w|+|β|)+|b| *(|p.2.1|+|p.2.2|)) ≤ 4*K*M := by
    nlinarith only [he1,he2,he3,he4]
  have hmul := mul_le_mul_of_nonneg_left hsum (show 0 ≤ L*(N/r) by positivity)
  have heq : L*(N/r)*(r*N*(|p.1| *(|w|+|β|)+|b| *(|p.2.1|+|p.2.2|))) =
      L*(n:ℝ)*(|p.1| *(|w|+|β|)+|b| *(|p.2.1|+|p.2.2|)) := by
    rw [← hN2]
    field_simp [hr.ne']
  rw [heq] at hmul
  nlinarith only [hmul]

/-- Lipschitz control of the exponential map on a fixed upper-bounded interval. -/
theorem exp_lipschitz_upper {x y W : ℝ} (hx : x ≤ W) (hy : y ≤ W) :
    |Real.exp x-Real.exp y| ≤ Real.exp W*|x-y| := by
  wlog h : x ≤ y generalizing x y
  · rw [abs_sub_comm (Real.exp x) (Real.exp y),abs_sub_comm x y]
    exact this hy hx (le_of_not_ge h)
  rw [abs_of_nonpos (sub_nonpos.mpr (Real.exp_le_exp.mpr h)),abs_of_nonpos (sub_nonpos.mpr h)]
  have he := Real.add_one_le_exp (x-y)
  have hp := mul_le_mul_of_nonneg_left (show 1-Real.exp (x-y) ≤ y-x by linarith only [he]) (Real.exp_pos y).le
  have hh := mul_le_mul_of_nonneg_right (Real.exp_le_exp.mpr hy) (sub_nonneg.mpr h)
  have heq : Real.exp y*(1-Real.exp (x-y)) = Real.exp y-Real.exp x := by
    rw [mul_sub,mul_one,← Real.exp_add]
    congr 1
    ring
  rw [heq] at hp
  linarith only [hp,hh]


end Asymptotics.Endpoint.GEV

end
