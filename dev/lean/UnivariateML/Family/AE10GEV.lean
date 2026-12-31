module

public import UnivariateML.Family.EVGEV
public import UnivariateML.Family.AE3GEV
public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.JoinsGEV

import Mathlib.Analysis.Analytic.Order
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-count GEV uniqueness on the fitted branch

## Deviations

The fixed-count results treat the whole fitted branch and use ordered
coordinates for the distinct levels. Two of the three source-specific finite
crossing examples are proved later, in `CX1GEVHeld.held_scale_crossing` and
`CX1GEVHeld.held_location_crossing`, without counting the other winners. The
all-free example remains open.
-/

@[expose] public section

namespace UnivariateML.AE10GEV

open Set Real Filter MeasureTheory
open scoped Topology

noncomputable section

/-- The strict-support log-density score in the observation coordinate. -/
def spatialScore (ξ x : ℝ) (p : ℝ × ℝ) : ℝ :=
  if ξ = 0 then (exp (-((x-p.1)/p.2)) - 1) / p.2
  else (GEV.supportArg ξ x p ^ (-1/ξ) - (1 + ξ)) /
    (p.2 * GEV.supportArg ξ x p)

private theorem cell_deriv {ξ x : ℝ} {p : ℝ × ℝ}
    (hs : 0 < p.2) (hx : 0 < GEV.supportArg ξ x p) :
    HasDerivAt (fun y ↦ EVGEV.logCell ξ y p) (spatialScore ξ x p) x := by
  have hy := ((hasDerivAt_id x).sub_const p.1).div_const p.2
  by_cases h : ξ = 0
  · subst ξ
    convert (hy.const_sub (-log p.2)).sub hy.neg.exp using 1
    · ext y
      simp [EVGEV.logCell]
    · simp only [spatialScore, ite_true, id_eq, Pi.neg_apply]
      ring
  · have ht := (hy.const_mul ξ).const_add 1
    change HasDerivAt (GEV.supportArg ξ · p) (ξ * (1 / p.2)) x at ht
    have hz := (hasDerivAt_rpow_const (x := GEV.supportArg ξ x p)
      (p := -1/ξ) (Or.inl hx.ne')).comp x ht
    convert (((ht.log hx.ne').const_mul (-1 / ξ - 1)).const_add (-log p.2)).sub hz using 1
    · ext y
      simp [EVGEV.logCell, h]
    · rw [spatialScore, ite_eq_right h]
      rw [rpow_sub hx]
      simp only [rpow_one]
      field_simp [hs.ne', hx.ne', h]
      ring

private def logDiv (u : ℝ) : ℝ := if u = 0 then 1 else log (1+u)/u

private theorem logDiv_analytic {u : ℝ} (hu : -1 < u) : AnalyticAt ℝ logDiv u := by
  by_cases h : u = 0
  · subst u
    let f : ℝ → ℝ := fun t ↦ log (1+t)
    have harg : AnalyticAt ℝ (fun t : ℝ ↦ 1+t) 0 := analyticAt_const.add analyticAt_id
    have hlog : AnalyticAt ℝ f 0 :=
      (analyticAt_log (by norm_num : (0 : ℝ) < 1+0)).comp (g := log) (x := 0) harg
    have hder : deriv f 0 = 1 := by
      have hh : HasDerivAt (fun t : ℝ ↦ 1+t) 1 0 := (hasDerivAt_id 0).const_add 1
      simpa [f] using (hh.log (by norm_num)).deriv
    obtain ⟨F,hF,hEq⟩ := hlog.exists_eventuallyEq_sum_add_pow_mul 2
    have h₁ : ∀ᶠ t : ℝ in 𝓝 0, log (1+t) = t+t^2*F t := by
      simpa [Finset.sum_range_succ, iteratedDeriv_succ, smul_eq_mul, hder, f] using hEq
    have hmain : AnalyticAt ℝ (fun t : ℝ ↦ 1+t*F t) 0 :=
      analyticAt_const.add (analyticAt_id.mul hF)
    apply hmain.congr
    filter_upwards [h₁] with t ht
    by_cases ht₀ : t = 0
    · simp [logDiv, ht₀]
    · rw [logDiv, ite_eq_right ht₀, ht]
      field_simp
  · have hlog : AnalyticAt ℝ (fun t : ℝ ↦ log (1+t)) u :=
      (analyticAt_log (by linarith : 0 < 1+u)).comp (analyticAt_const.add analyticAt_id)
    apply (hlog.div analyticAt_id h).congr
    filter_upwards [(isOpen_ne (x := (0 : ℝ))).mem_nhds h] with t ht
    exact (ite_eq_right (show t ≠ 0 from ht)).symm

/-- The strict-support GEV log density is jointly analytic through the
shape-zero Gumbel member. -/
theorem logCell_analytic {ξ x m s : ℝ} (hs : 0 < s)
    (hx : 0 < GEV.supportArg ξ x (m,s)) :
    AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ EVGEV.logCell z.1 z.2.2.2 (z.2.1,z.2.2.1))
      (ξ,m,s,x) := by
  let a : ℝ × ℝ × ℝ × ℝ := (ξ,m,s,x)
  let Z (q : ℝ × ℝ × ℝ × ℝ) := (q.2.2.2-q.2.1)/q.2.2.1
  let V (q : ℝ × ℝ × ℝ × ℝ) := q.1 * Z q
  have hl : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦ q.2.1) a :=
    analyticAt_fst.comp analyticAt_snd
  have hs' : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦ q.2.2.1) a :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_snd)
  have hx' : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦ q.2.2.2) a :=
    analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd)
  have hZ : AnalyticAt ℝ Z a := (hx'.sub hl).div hs' hs.ne'
  have hV : AnalyticAt ℝ V a := analyticAt_fst.mul hZ
  have harg : -1 < V a := by
    change 0 < 1 + V a at hx
    linarith
  have hL : AnalyticAt ℝ (fun q ↦ Z q * logDiv (V q)) a :=
    hZ.mul ((logDiv_analytic harg).comp hV)
  have hξ' : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦ 1+q.1) a :=
    analyticAt_const.add analyticAt_fst
  have hE : AnalyticAt ℝ (fun q ↦ exp (-(Z q * logDiv (V q)))) a := hL.neg.rexp
  have hlog : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦ log q.2.2.1) a :=
    (analyticAt_log hs).comp (g := log) (x := a) hs'
  have h : AnalyticAt ℝ (fun q : ℝ × ℝ × ℝ × ℝ ↦
      -log q.2.2.1 - (1+q.1)*(Z q*logDiv (V q)) - exp (-(Z q*logDiv (V q)))) a :=
    (hlog.neg.sub (hξ'.mul hL)).sub hE
  apply h.congr
  filter_upwards [hV.continuousAt (Ioi_mem_nhds harg)] with q hq
  by_cases hz : q.1 = 0
  · simp [EVGEV.logCell, logDiv, hz, Z, V]
  have harg' : 0 < 1+V q := by change -1 < V q at hq; linarith
  have he : Z q * logDiv (V q) = log (1+V q)/q.1 := by
    by_cases hq₀ : Z q = 0
    · simp [V,hq₀]
    · rw [logDiv, ite_eq_right (mul_ne_zero hz hq₀)]
      unfold V
      field_simp
  rw [he, EVGEV.logCell, ite_eq_right hz]
  change _ = -log q.2.2.1 + (-1/q.1-1)*log (1+V q) - (1+V q)^(-1/q.1)
  rw [rpow_def_of_pos harg']
  congr 1
  · field_simp
    ring
  · congr 1
    ring

private theorem convex_not_affine_at_three {a u v w A B : ℝ} (ha : 1 < a)
    (hu : 0 < u) (huv : u < v) (hvw : v < w)
    (h₁ : u^a = A+B*u) (h₂ : v^a = A+B*v) (h₃ : w^a = A+B*w) : False := by
  let j : ℝ := (w-v)/(w-u)
  let k : ℝ := (v-u)/(w-u)
  have hj : 0 < j := div_pos (sub_pos.mpr hvw) (sub_pos.mpr (huv.trans hvw))
  have hk : 0 < k := div_pos (sub_pos.mpr huv) (sub_pos.mpr (huv.trans hvw))
  have h₀ : w-u ≠ 0 := (sub_pos.mpr (huv.trans hvw)).ne'
  have hjk : j+k = 1 := by dsimp [j,k]; field_simp; ring
  have hcomb : j*u+k*w = v := by dsimp [j,k]; field_simp; ring
  have h := (strictConvexOn_rpow ha).2 (show u ∈ Ici 0 from hu.le)
    (show w ∈ Ici 0 from (hu.trans (huv.trans hvw)).le) (huv.trans hvw).ne hj hk hjk
  simp only [smul_eq_mul] at h
  rw [hcomb,h₁,h₂,h₃] at h
  nlinarith only [h, congrArg (A * ·) hjk, congrArg (B * ·) hcomb]

/-- A strictly supported fitted GEV shape above minus one cannot have the
same spatial score as a reverse exponential at three ordered levels. -/
theorem reverse_score_separation {ξ x y z s : ℝ} {p : ℝ × ℝ}
    (hξ : -1 < ξ) (hs : 0 < s) (hp : 0 < p.2) (hxy : x < y) (hyz : y < z)
    (hx : 0 < GEV.supportArg ξ x p) (hy : 0 < GEV.supportArg ξ y p)
    (hz : 0 < GEV.supportArg ξ z p) :
    ¬ (spatialScore ξ x p = 1/s ∧ spatialScore ξ y p = 1/s ∧
      spatialScore ξ z p = 1/s) := by
  rintro ⟨ex,ey,ez⟩
  rcases lt_trichotomy ξ 0 with hn | h₀ | hpos
  · have hr : 1 < -1/ξ := by
      apply (lt_div_iff_of_neg hn).mpr
      simpa using hξ
    have anti (a b : ℝ) (hab : a < b) : GEV.supportArg ξ b p < GEV.supportArg ξ a p := by
      unfold GEV.supportArg
      exact add_lt_add_right (mul_lt_mul_of_neg_left
        (div_lt_div_of_pos_right (sub_lt_sub_right hab _) hp) hn) _
    have line (t : ℝ) (ht : 0 < GEV.supportArg ξ t p) (he : spatialScore ξ t p = 1/s) :
        GEV.supportArg ξ t p ^ (-1/ξ) = 1+ξ + (p.2/s)*GEV.supportArg ξ t p := by
      rw [spatialScore, ite_eq_right hn.ne] at he
      have h := (div_eq_iff (mul_pos hp ht).ne').mp he
      linarith only [h, show (1/s)*(p.2*GEV.supportArg ξ t p) =
        (p.2/s)*GEV.supportArg ξ t p by ring]
    exact convex_not_affine_at_three hr hz (anti y z hyz) (anti x y hxy)
      (line z hz ez) (line y hy ey) (line x hx ex)
  · subst ξ
    simp only [spatialScore, ite_true] at ex ey
    have h := (div_lt_div_of_pos_right (sub_lt_sub_right hxy p.1) hp)
    have he : exp (-((y-p.1)/p.2)) < exp (-((x-p.1)/p.2)) := exp_lt_exp.mpr (by linarith)
    have hh := div_lt_div_of_pos_right (sub_lt_sub_right he 1) hp
    rw [ex,ey] at hh
    exact (lt_irrefl _ hh)
  · have ht : GEV.supportArg ξ x p < GEV.supportArg ξ y p := by
      unfold GEV.supportArg
      exact add_lt_add_right (mul_lt_mul_of_pos_left
        (div_lt_div_of_pos_right (sub_lt_sub_right hxy _) hp) hpos) _
    have hpow := rpow_lt_rpow_of_neg hx ht (div_neg_of_neg_of_pos (by norm_num : (-1 : ℝ) < 0) hpos)
    have line (t : ℝ) (h : 0 < GEV.supportArg ξ t p)
        (he : spatialScore ξ t p = 1/s) :
        GEV.supportArg ξ t p ^ (-1/ξ) = 1+ξ + (p.2/s)*GEV.supportArg ξ t p := by
      rw [spatialScore, ite_eq_right hpos.ne'] at he
      have hh := (div_eq_iff (mul_pos hp h).ne').mp he
      linarith only [hh, show (1/s)*(p.2*GEV.supportArg ξ t p) =
        (p.2/s)*GEV.supportArg ξ t p by ring]
    rw [line y hy ey, line x hx ex] at hpow
    have hm := mul_lt_mul_of_pos_left ht (div_pos hp hs)
    linarith only [hpow, hm]

open ContinuousLinearMap

/-- On the held-location reverse contact, the scale is the difference
between the indexed maximum and the fixed location. This derivative
includes the variation of that scale. -/
private theorem reverse_held_location_contact_hasDeriv {n : ℕ}
    (w : Fin n → ℕ) (i : Fin n) (m : ℝ) (x : Fin n → ℝ) (hs : m < x i) :
    HasFDerivAt (fun y ↦ AE3GEV.reverseLikelihood w y (m, y i - m))
      (∑ j, (w j : ℝ) •
        ((x i - m)⁻¹ • (proj j : (Fin n → ℝ) →L[ℝ] ℝ) -
          (((x i - m)⁻¹ + (x j - m) / (x i - m)^2)) • proj i)) x := by
  have hne : x i - m ≠ 0 := (sub_pos.mpr hs).ne'
  unfold AE3GEV.reverseLikelihood
  apply HasFDerivAt.fun_sum
  intro j _
  let I : (Fin n → ℝ) →L[ℝ] ℝ := proj i
  let J : (Fin n → ℝ) →L[ℝ] ℝ := proj j
  have hi := (I.hasFDerivAt (x := x)).sub_const m
  have hj := (J.hasFDerivAt (x := x)).sub_const m
  have hlog := (hasDerivAt_log hne).comp_hasFDerivAt x hi
  have hinv := (hasDerivAt_inv hne).comp_hasFDerivAt x hi
  have hrat := hj.mul hinv
  have hd := ((hlog.neg.sub_const 1).add hrat).const_mul (w j : ℝ)
  convert hd using 1
  · ext y
    simp [I,J,div_eq_mul_inv]
  · ext y
    simp [I,J,smul_eq_mul,div_eq_mul_inv]
    ring

/-- In a noncontact coordinate the moving-scale derivative equals the
ordinary reverse-exponential score times that observation's count. -/
private theorem reverse_held_location_contact_coordinate {n : ℕ}
    (w : Fin n → ℕ) {i j : Fin n} (hji : j ≠ i)
    (m : ℝ) (x : Fin n → ℝ) (hs : m < x i) :
    fderiv ℝ (fun y ↦ AE3GEV.reverseLikelihood w y (m, y i - m)) x (Pi.single j 1) =
      (w j : ℝ) / (x i - m) := by
  rw [(reverse_held_location_contact_hasDeriv w i m x hs).fderiv]
  simp only [sum_apply, smul_apply, sub_apply, proj_apply, smul_eq_mul,
    Pi.single_eq_of_ne hji.symm, mul_zero, sub_zero]
  rw [Finset.sum_eq_single j]
  · simp [div_eq_mul_inv]
  · intro k _ hkj
    simp [Pi.single_eq_of_ne hkj]
  · simp

private def scoreCLM {n : ℕ} (w : Fin n → ℕ) (p : EVGEV.Parameters) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ j, ((w j : ℝ) * spatialScore p.1 (x j) p.2) • proj j

private theorem sum_proj_single {n : ℕ} (a : Fin n → ℝ) (j : Fin n) :
    (∑ k, a k • (proj k : (Fin n → ℝ) →L[ℝ] ℝ)) (Pi.single j 1) = a j := by
  simp only [sum_apply, smul_apply, proj_apply, smul_eq_mul]
  rw [Finset.sum_eq_single j]
  · simp
  · intro k _ hk
    simp [Pi.single_eq_of_ne hk]
  · simp

private theorem reverse_fixed_scale_coordinate {n : ℕ} (w : Fin n → ℕ) (s : ℝ)
    {i j : Fin n} (hji : j ≠ i) :
    AE3GEV.contactDerivative w i s (Pi.single j 1) = (w j : ℝ)/s := by
  unfold AE3GEV.contactDerivative
  simp only [sum_apply, smul_apply, sub_apply, proj_apply, smul_eq_mul,
    Pi.single_eq_of_ne hji.symm, sub_zero]
  rw [Finset.sum_eq_single j]
  · simp
  · intro k _ hk
    simp [Pi.single_eq_of_ne hk]
  · simp

private theorem spatialScore_analyticAt {ξ m s x : ℝ} (hs : 0 < s)
    (hx : 0 < GEV.supportArg ξ x (m,s)) :
    AnalyticAt ℝ (fun z : EVGEV.Parameters × ℝ ↦ spatialScore z.1.1 z.2 z.1.2)
      ((ξ,m,s),x) := by
  let f : EVGEV.Parameters × ℝ → ℝ := fun z ↦ EVGEV.logCell z.1.1 z.2 z.1.2
  have hf : AnalyticAt ℝ f ((ξ,m,s),x) := by
    have g : AnalyticAt ℝ (fun z : EVGEV.Parameters × ℝ ↦
        (z.1.1,z.1.2.1,z.1.2.2,z.2)) ((ξ,m,s),x) :=
      (analyticAt_fst.comp analyticAt_fst).prod
        ((analyticAt_fst.comp (analyticAt_snd.comp analyticAt_fst)).prod
          ((analyticAt_snd.comp (analyticAt_snd.comp analyticAt_fst)).prod analyticAt_snd))
    exact (logCell_analytic hs hx).comp (x := ((ξ,m,s),x)) g
  let E : EVGEV.Parameters × ℝ := (0,1)
  have hc : AnalyticAt ℝ (fun z ↦ fderiv ℝ f z E) ((ξ,m,s),x) :=
    ((ContinuousLinearMap.apply ℝ ℝ E).analyticAt _).comp hf.fderiv
  apply hc.congr
  have hscale : ∀ᶠ z : EVGEV.Parameters × ℝ in 𝓝 ((ξ,m,s),x), 0 < z.1.2.2 :=
    (show Continuous (fun z : EVGEV.Parameters × ℝ ↦ z.1.2.2) by fun_prop).continuousAt
      (Ioi_mem_nhds hs)
  have hcarg : ContinuousAt (fun z : EVGEV.Parameters × ℝ ↦
      GEV.supportArg z.1.1 z.2 z.1.2) ((ξ,m,s),x) := by
    unfold GEV.supportArg
    fun_prop (disch := exact hs.ne')
  filter_upwards [hscale,hcarg (Ioi_mem_nhds hx), hf.eventually_analyticAt] with z hsz harg hz
  have hpath : HasDerivAt (fun t : ℝ ↦ (z.1,t)) E z.2 :=
    (hasDerivAt_const z.2 z.1).prodMk (hasDerivAt_id z.2)
  have hfd := hz.differentiableAt.hasFDerivAt.comp_hasDerivAt z.2 hpath
  exact ((hfd : HasDerivAt (fun t ↦ EVGEV.logCell z.1.1 t z.1.2) _ z.2).unique
    (cell_deriv hsz harg))

private theorem spatialScore_continuousAt {ξ m s x : ℝ} (hs : 0 < s)
    (hx : 0 < GEV.supportArg ξ x (m,s)) :
    ContinuousAt (fun z : EVGEV.Parameters × ℝ ↦ spatialScore z.1.1 z.2 z.1.2)
      ((ξ,m,s),x) := (spatialScore_analyticAt hs hx).continuousAt

/-- Weighted log likelihood on the fitted level coordinates. -/
def weightedLog {n : ℕ} (w : Fin n → ℕ) (p : EVGEV.Parameters)
    (x : Fin n → ℝ) : ℝ := ∑ j, (w j : ℝ) * EVGEV.logCell p.1 (x j) p.2

private theorem weighted_deriv {n : ℕ} (w : Fin n → ℕ) (p : EVGEV.Parameters)
    (x : Fin n → ℝ) (hs : 0 < p.2.2) (hx : ∀ j, 0 < GEV.supportArg p.1 (x j) p.2) :
    HasFDerivAt (weightedLog w p) (scoreCLM w p x) x := by
  unfold weightedLog scoreCLM
  apply HasFDerivAt.fun_sum
  intro j _
  have hs' := ((cell_deriv hs (hx j)).const_mul (w j : ℝ)).comp_hasFDerivAt x
    (proj j : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
  exact hs'

private theorem reverse_eq_weighted {n : ℕ} (w : Fin n → ℕ)
    (x : Fin n → ℝ) (p : ℝ × ℝ) :
    weightedLog w (-1,p) x = AE3GEV.reverseLikelihood w x p := by
  unfold weightedLog AE3GEV.reverseLikelihood
  apply Finset.sum_congr rfl
  intro i _
  congr 1
  norm_num [EVGEV.logCell, GEV.supportArg]
  ring

private theorem strict_chart_regularity {n : ℕ} (w : Fin n → ℕ)
    {H : Set EVGEV.Parameters} {K : Set (H × (Fin n → ℝ))}
    (hk : ∀ p x, (p,x) ∈ K → 0 < p.val.2.2 ∧
      ∀ j, 0 < GEV.supportArg p.val.1 (x j) p.val.2) :
    ContinuousOn (fun z : H × (Fin n → ℝ) ↦ weightedLog w z.1.val z.2) K ∧
      ContinuousOn (fun z : H × (Fin n → ℝ) ↦ scoreCLM w z.1.val z.2) K := by
  constructor
  · apply continuousOn_finsetSum
    intro j _ z hz
    apply ContinuousAt.continuousWithinAt
    have hp := hk z.1 z.2 hz
    have h := (logCell_analytic hp.1 (hp.2 j)).continuousAt
    let M (z : H × (Fin n → ℝ)) : ℝ × ℝ × ℝ × ℝ :=
        (z.1.val.1,z.1.val.2.1,z.1.val.2.2,z.2 j)
    have hm : Continuous M := by unfold M; fun_prop
    exact (ContinuousAt.comp' (f := M) (x := z) h hm.continuousAt).const_mul _
  · apply continuousOn_finsetSum
    intro j _ z hz
    apply ContinuousAt.continuousWithinAt
    have hp := hk z.1 z.2 hz
    have h := spatialScore_continuousAt hp.1 (hp.2 j)
    let M (z : H × (Fin n → ℝ)) : EVGEV.Parameters × ℝ := (z.1.val,z.2 j)
    have hm : Continuous M := by unfold M; fun_prop
    exact ((ContinuousAt.comp' (f := M) (x := z) h hm.continuousAt).const_mul _).smul
      continuousAt_const

private theorem strict_chart_open {n : ℕ} {H : Set EVGEV.Parameters} :
    IsOpen {z : H × (Fin n → ℝ) | -1 < z.1.val.1 ∧ 0 < z.1.val.2.2 ∧
      ∀ j, 0 < GEV.supportArg z.1.val.1 (z.2 j) z.1.val.2} := by
  rw [isOpen_iff_mem_nhds]
  intro z hz
  have hs : 0 < z.1.val.2.2 := hz.2.1
  have ha : Continuous (fun y : H × (Fin n → ℝ) ↦ y.1.val.1) := by fun_prop
  have hb : Continuous (fun y : H × (Fin n → ℝ) ↦ y.1.val.2.2) := by fun_prop
  have hc (j : Fin n) : ContinuousAt (fun y : H × (Fin n → ℝ) ↦
      GEV.supportArg y.1.val.1 (y.2 j) y.1.val.2) z := by
    unfold GEV.supportArg
    fun_prop (disch := exact hs.ne')
  filter_upwards [ha.continuousAt (Ioi_mem_nhds hz.1),
    hb.continuousAt (Ioi_mem_nhds hs),
    eventually_all.mpr (fun j : Fin n ↦ hc j (Ioi_mem_nhds (hz.2.2 j)))]
    with y hy hy' hy''
  exact ⟨hy,hy',hy''⟩

private theorem no_mixed_contact_height_tie {n : ℕ} (w : Fin n → ℕ)
    (hw : ∀ j, 0 < w j) {H : Set EVGEV.Parameters} {E : Set ℝ}
    (hH : IsClosed H) (hE : IsClosed E)
    (hshapeBound : ∀ p ∈ H, p.1 ≤ 1)
    (hsc : ∀ q ∈ H, q.1 = -1 → q.2.2 ∈ E)
    (hcontact : ∀ s ∈ E, ∀ m : ℝ, (-1,m,s) ∈ H) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → p ∈ H → q ∈ H →
        -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
        weightedLog w p x ≠ weightedLog w q x := by
  by_cases hn : 4 ≤ n
  swap
  · exact Filter.Eventually.of_forall fun _ h ↦ (hn h).elim
  let : LocallyCompactSpace H := hH.locallyCompactSpace
  let : LocallyCompactSpace E := hE.locallyCompactSpace
  let A := Fin n → ℝ
  let k : Fin n := ⟨n-1,by omega⟩
  let S : Set (H × A) := {z | -1 < z.1.val.1 ∧ 0 < z.1.val.2.2 ∧
    ∀ j, 0 < GEV.supportArg z.1.val.1 (z.2 j) z.1.val.2}
  let T : Set (E × A) := {z | 0 < z.1.val ∧ ∀ j ≠ k, z.2 j < z.2 k}
  let L (p : H) (x : A) := weightedLog w p.val x
  let R (s : E) (x : A) := AE3GEV.reverseLikelihood w x (x k-s.val,s.val)
  let D (p : H) (x : A) := scoreCLM w p.val x
  let B (s : E) (_ : A) := AE3GEV.contactDerivative w k s.val
  have hT : IsOpen T := by
    have he : T = ((fun z : E × A ↦ z.1.val) ⁻¹' Ioi 0) ∩
        ⋂ j : Fin n, if j = k then univ else {z : E × A | z.2 j < z.2 k} := by
      ext z
      simp only [T,mem_inter_iff,mem_preimage,mem_Ioi,mem_iInter,mem_ofPred_eq]
      refine and_congr_right fun _ ↦ forall_congr' fun j ↦ ?_
      by_cases h : j = k
      · simp [h]
      · simp [h]
    rw [he]
    exact (isOpen_Ioi.preimage (continuous_subtype_val.comp continuous_fst)).inter
      (isOpen_iInter_of_finite fun j ↦ by split <;> first | exact isOpen_univ | exact isOpen_lt (by fun_prop) (by fun_prop))
  have hR : ContinuousOn (fun z : E × A ↦ R z.1 z.2) T := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold R AE3GEV.reverseLikelihood
    have hs : z.1.val ≠ 0 := hz.1.ne'
    fun_prop (disch := exact hs)
  have hB : ContinuousOn (fun z : E × A ↦ B z.1 z.2) T := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold B AE3GEV.contactDerivative
    have hs : z.1.val ≠ 0 := hz.1.ne'
    fun_prop (disch := exact hs)
  have hS : IsOpen S := strict_chart_open
  have ⟨hL,hD⟩ := strict_chart_regularity w (K := S) (fun _ _ hz ↦ ⟨hz.2.1,hz.2.2⟩)
  have hd (p : H) (x : A) (h : (p,x) ∈ S) : HasFDerivAt (L p) (D p x) x :=
    weighted_deriv w p.val x h.2.1 h.2.2
  have hb (s : E) (x : A) (_ : (s,x) ∈ T) : HasFDerivAt (R s) (B s x) x :=
    AE3GEV.reverse_contact_hasDeriv w k s.val x
  have hae := AE7Envelope.ae_cross_derivative hS hT hL hR hD hB hd hb (volume : Measure A)
  filter_upwards [hae] with x hx _ horder p q hp hq hpH hqH hshape hrev hpmax heq
  let scale : E := ⟨q.2.2,hsc q hqH hrev⟩
  have hqscale : 0 < q.2.2 := hq.2.1
  have hqarg (j : Fin n) : x j ≤ q.2.1+q.2.2 := by
    have h := hq.2.2 j
    rw [hrev] at h
    simp only [ite_true, GEV.supportArg, neg_mul, one_mul] at h
    have hh : (x j-q.2.1)/q.2.2 ≤ 1 := by linarith
    simpa [sub_le_iff_le_add,add_comm] using (div_le_iff₀ hqscale).mp hh
  have hmaximum (j : Fin n) : x j ≤ x k := by
    have hj : j ≤ k := by change j.val ≤ n-1; omega
    rcases hj.eq_or_lt with rfl | h
    · rfl
    · exact (horder j k h).le
  have hTmem (s : E) (hs : 0 < s.val) : (s,x) ∈ T := by
    refine ⟨hs,fun j hj ↦ horder j k ?_⟩
    have : j ≤ k := by change j.val ≤ n-1; omega
    exact lt_of_le_of_ne this hj
  have hRfeas (s : ℝ) (hs : 0 < s) : (-1,x k-s,s) ∈ EVGEV.domain x := by
    refine ⟨by norm_num,hs,fun j ↦ ?_⟩
    simp only [ite_true, GEV.supportArg, neg_mul, one_mul]
    have h : (x j-(x k-s))/s ≤ 1 := (div_le_iff₀ hs).mpr (by linarith [hmaximum j])
    linarith
  have hRle : weightedLog w q x ≤ R scale x := by
    have hloc : x k-q.2.2 ≤ q.2.1 := by linarith [hqarg k]
    have hv : q = (-1,q.2) := Prod.ext hrev rfl
    rw [show weightedLog w q x = AE3GEV.reverseLikelihood w x q.2 from
      hv.symm ▸ reverse_eq_weighted w x q.2]
    unfold R AE3GEV.reverseLikelihood
    apply Finset.sum_le_sum
    intro j _
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
    have hdiff : x j - q.2.1 ≤ x j - (x k-q.2.2) := by linarith
    exact add_le_add_right (div_le_div_of_nonneg_right hdiff hqscale.le) _
  let p' : H := ⟨p,hpH⟩
  have hpwin : UniqueAE.Winner S L x p' := by
    refine ⟨⟨hshape,hp.2.1,fun j ↦ ?_⟩,fun r hr ↦ hpmax ?_⟩
    · simpa [p', show p.1 ≠ -1 from hshape.ne'] using hp.2.2 j
    · exact ⟨⟨⟨hr.1.le,hshapeBound r.val r.property⟩,hr.2.1,fun j ↦ by
        simpa [show r.val.1 ≠ -1 from hr.1.ne'] using hr.2.2 j⟩,r.property⟩
  have hheight (s : E) (hs : 0 < s.val) : R s x ≤ L p' x := by
    rw [show R s x = weightedLog w (-1,x k-s.val,s.val) x from
      (reverse_eq_weighted w x _).symm]
    exact hpmax ⟨hRfeas s.val hs,hcontact s.val s.property _⟩
  have heq' : L p' x = R scale x := le_antisymm (heq.le.trans hRle) (hheight scale hqscale)
  have hqwin : UniqueAE.Winner T R x scale :=
    ⟨hTmem _ hqscale,fun s hs ↦ (hheight s hs.1).trans heq'.le⟩
  have hgr := hx p' scale hpwin hqwin heq'
  have hscore (j : Fin n) (hj : j ≠ k) : spatialScore p.1 (x j) p.2 = 1/q.2.2 := by
    have he := congrArg (fun f : A →L[ℝ] ℝ ↦ f (Pi.single j 1)) hgr
    change scoreCLM w p x (Pi.single j 1) = AE3GEV.contactDerivative w k q.2.2 (Pi.single j 1) at he
    unfold scoreCLM at he
    rw [sum_proj_single, reverse_fixed_scale_coordinate w _ hj] at he
    apply mul_left_cancel₀ (show (w j : ℝ) ≠ 0 by exact_mod_cast (hw j).ne')
    simpa [div_eq_mul_inv] using he
  let a : Fin n := ⟨0,by omega⟩
  let b : Fin n := ⟨1,by omega⟩
  let c : Fin n := ⟨2,by omega⟩
  have hvalid (j : Fin n) : 0 < GEV.supportArg p.1 (x j) p.2 := hpwin.1.2.2 j
  apply reverse_score_separation hshape hqscale hp.2.1
    (horder a b (by change (0 : ℕ) < 1; omega)) (horder b c (by change (1 : ℕ) < 2; omega))
    (hvalid a) (hvalid b) (hvalid c)
  exact ⟨hscore a (by intro h; have hh := congrArg Fin.val h; dsimp [a,k] at hh; omega),
    hscore b (by intro h; have hh := congrArg Fin.val h; dsimp [b,k] at hh; omega),
    hscore c (by intro h; have hh := congrArg Fin.val h; dsimp [c,k] at hh; omega)⟩

/-- In the all-free fitted GEV model a strict winner and an included
reverse-exponential winner have different heights almost everywhere
on a fixed positive-count chamber with at least four distinct levels. -/
theorem all_free_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x) p →
        weightedLog w p x ≠ weightedLog w q x := by
  let H : Set EVGEV.Parameters := {p | p.1 ≤ 1}
  have hH : IsClosed H := isClosed_le (by fun_prop) continuous_const
  have h := no_mixed_contact_height_tie w hw hH (isClosed_univ (X := ℝ))
    (fun _ hp ↦ hp) (fun _ _ _ ↦ trivial) (fun _ _ _ ↦ by norm_num [H])
  filter_upwards [h] with x hx hn horder p q hp hq hshape hrev hmax
  exact hx hn horder p q hp hq hp.1.2 hq.1.2 hshape hrev
    (fun _ hr ↦ hmax hr.1)

/-- At held positive scale, strict support and the included reverse
exponential have different winning heights almost everywhere on a
fixed positive-count chamber of at least four distinct levels. -/
theorem held_scale_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j)
    (s : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → p.2.2 = s → q.2.2 = s →
        -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ {r | r.2.2 = s}) p →
        weightedLog w p x ≠ weightedLog w q x := by
  let H : Set EVGEV.Parameters := {p | p.1 ≤ 1 ∧ p.2.2 = s}
  have h₁ : Continuous (fun p : EVGEV.Parameters ↦ p.1) := continuous_fst
  have h₂ : Continuous (fun p : EVGEV.Parameters ↦ p.2.2) := by fun_prop
  have hH : IsClosed H := (isClosed_le h₁ continuous_const).inter
    (isClosed_eq h₂ continuous_const)
  have h := no_mixed_contact_height_tie w hw hH (isClosed_singleton (x := s))
    (fun _ hp ↦ hp.1) (fun _ hp _ ↦ hp.2)
    (fun t ht _ ↦ ⟨by norm_num,mem_singleton_iff.mp ht⟩)
  filter_upwards [h] with x hx hn horder p q hp hq hps hqs hshape hrev hmax
  exact hx hn horder p q hp hq ⟨hp.1.2,hps⟩ ⟨hq.1.2,hqs⟩ hshape hrev
    (fun _ hr ↦ hmax ⟨hr.1,hr.2.2⟩)

private def locationContactCLM {n : ℕ} (w : Fin n → ℕ) (i : Fin n) (m : ℝ)
    (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ j, (w j : ℝ) •
    ((x i-m)⁻¹ • proj j - ((x i-m)⁻¹ + (x j-m)/(x i-m)^2) • proj i)

private def slackCLM {n : ℕ} (w : Fin n → ℕ) (s : ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ j, ((w j : ℝ)/s) • proj j

private theorem slack_hasDeriv {n : ℕ} (w : Fin n → ℕ) (m s : ℝ) (x : Fin n → ℝ) :
    HasFDerivAt (fun y ↦ AE3GEV.reverseLikelihood w y (m,s)) (slackCLM w s) x := by
  unfold AE3GEV.reverseLikelihood slackCLM
  apply HasFDerivAt.fun_sum
  intro j _
  let J : (Fin n → ℝ) →L[ℝ] ℝ := proj j
  have hj := ((((J.hasFDerivAt (x := x)).sub_const m).mul_const s⁻¹).const_add
    (-log s-1)).const_mul (w j : ℝ)
  convert hj using 1
  · funext y
    simp [J,div_eq_mul_inv]
  · simp [J,smul_smul,div_eq_mul_inv]

/-- At fixed location, tied strict and reverse-exponential winners
are excluded almost everywhere. This includes both a slack reverse
support and a reverse endpoint moving with the largest observation. -/
theorem held_location_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j)
    (m : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → p.2.1 = m → q.2.1 = m →
        -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ {r | r.2.1 = m}) p →
        weightedLog w p x ≠ weightedLog w q x := by
  by_cases hn : 4 ≤ n
  swap
  · exact Filter.Eventually.of_forall fun _ h ↦ (hn h).elim
  let A := Fin n → ℝ
  let H : Set EVGEV.Parameters := {p | p.1 ≤ 1 ∧ p.2.1 = m}
  have h₁ : Continuous (fun p : EVGEV.Parameters ↦ p.1) := continuous_fst
  have h₂ : Continuous (fun p : EVGEV.Parameters ↦ p.2.1) := by fun_prop
  have hH : IsClosed H := (isClosed_le h₁ continuous_const).inter
    (isClosed_eq h₂ continuous_const)
  let : LocallyCompactSpace H := hH.locallyCompactSpace
  let k : Fin n := ⟨n-1,by omega⟩
  let S : Set (H × A) := {z | -1 < z.1.val.1 ∧ 0 < z.1.val.2.2 ∧
    ∀ j, 0 < GEV.supportArg z.1.val.1 (z.2 j) z.1.val.2}
  let L (p : H) (x : A) := weightedLog w p.val x
  let D (p : H) (x : A) := scoreCLM w p.val x
  have hS : IsOpen S := strict_chart_open
  have ⟨hL,hD⟩ := strict_chart_regularity w (K := S) (fun _ _ hz ↦ ⟨hz.2.1,hz.2.2⟩)
  have hd (p : H) (x : A) (h : (p,x) ∈ S) : HasFDerivAt (L p) (D p x) x :=
    weighted_deriv w p.val x h.2.1 h.2.2
  let V : Set (ℝ × A) := {z | 0 < z.1 ∧ ∀ j, z.2 j < m+z.1}
  let M (s : ℝ) (x : A) := AE3GEV.reverseLikelihood w x (m,s)
  let B (s : ℝ) (_ : A) := slackCLM w s
  have hV : IsOpen V := by
    have he : V = (Prod.fst ⁻¹' Ioi 0) ∩ ⋂ j : Fin n, {z : ℝ × A | z.2 j < m+z.1} := by
      ext z
      simp [V]
    rw [he]
    exact (isOpen_Ioi.preimage continuous_fst).inter
      (isOpen_iInter_of_finite fun j ↦ isOpen_lt (by fun_prop) (by fun_prop))
  have hM : ContinuousOn (fun z : ℝ × A ↦ M z.1 z.2) V := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold M AE3GEV.reverseLikelihood
    have hs : z.1 ≠ 0 := hz.1.ne'
    fun_prop (disch := exact hs)
  have hB : ContinuousOn (fun z : ℝ × A ↦ B z.1 z.2) V := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold B slackCLM
    have hs : z.1 ≠ 0 := hz.1.ne'
    fun_prop (disch := exact hs)
  have hb (s : ℝ) (x : A) (_ : (s,x) ∈ V) : HasFDerivAt (M s) (B s x) x :=
    slack_hasDeriv w m s x
  have haeV := AE7Envelope.ae_cross_derivative hS hV hL hM hD hB hd hb (volume : Measure A)
  let T : Set (Unit × A) := {z | m < z.2 k ∧ ∀ j ≠ k, z.2 j < z.2 k}
  let R (_ : Unit) (x : A) := AE3GEV.reverseLikelihood w x (m,x k-m)
  let C (_ : Unit) (x : A) := locationContactCLM w k m x
  have hT : IsOpen T := by
    have he : T = {z : Unit × A | m < z.2 k} ∩
        ⋂ j : Fin n, if j = k then univ else {z : Unit × A | z.2 j < z.2 k} := by
      ext z
      simp only [T,mem_inter_iff,mem_iInter,mem_ofPred_eq]
      refine and_congr_right fun _ ↦ forall_congr' fun j ↦ ?_
      by_cases h : j = k <;> simp [h]
    rw [he]
    exact (isOpen_lt continuous_const (by fun_prop)).inter
      (isOpen_iInter_of_finite fun j ↦ by
        split <;> first | exact isOpen_univ | exact isOpen_lt (by fun_prop) (by fun_prop))
  have hR : ContinuousOn (fun z : Unit × A ↦ R z.1 z.2) T := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold R AE3GEV.reverseLikelihood
    have hs : z.2 k-m ≠ 0 := (sub_pos.mpr hz.1).ne'
    fun_prop (disch := exact hs)
  have hC : ContinuousOn (fun z : Unit × A ↦ C z.1 z.2) T := by
    intro z hz
    apply ContinuousAt.continuousWithinAt
    unfold C locationContactCLM
    have hs : z.2 k-m ≠ 0 := (sub_pos.mpr hz.1).ne'
    fun_prop (disch := first | exact hs | exact pow_ne_zero _ hs)
  have hc (u : Unit) (x : A) (h : (u,x) ∈ T) : HasFDerivAt (R u) (C u x) x :=
    reverse_held_location_contact_hasDeriv w k m x h.1
  have haeT := AE7Envelope.ae_cross_derivative hS hT hL hR hD hC hd hc (volume : Measure A)
  filter_upwards [haeV,haeT] with x hVx hTx _ horder p q hp hq hpm hqm hshape hrev hm heq
  let p' : H := ⟨p,hp.1.2,hpm⟩
  have hpw : UniqueAE.Winner S L x p' := by
    refine ⟨⟨hshape,hp.2.1,fun j ↦ ?_⟩,fun r hr ↦ hm ?_⟩
    · simpa [p',show p.1 ≠ -1 from hshape.ne'] using hp.2.2 j
    · exact ⟨⟨⟨hr.1.le,r.property.1⟩,hr.2.1,fun j ↦ by
        simpa [show r.val.1 ≠ -1 from hr.1.ne'] using hr.2.2 j⟩,r.property.2⟩
  have hmax (j : Fin n) : j ≤ k := by change j.val ≤ n-1; omega
  have hlt (j : Fin n) (hj : j ≠ k) : x j < x k :=
    horder j k (lt_of_le_of_ne (hmax j) hj)
  have hqs : 0 < q.2.2 := hq.2.1
  have hqrew : q = (-1,m,q.2.2) := Prod.ext hrev (Prod.ext hqm rfl)
  have hbound : x k ≤ m+q.2.2 := by
    have h := hq.2.2 k
    rw [hqrew] at h
    simp only [ite_true, GEV.supportArg, neg_mul, one_mul] at h
    have hh : (x k-m)/q.2.2 ≤ 1 := by linarith
    have hv := (div_le_iff₀ hqs).mp hh
    linarith
  have hscore (j : Fin n) (hj : j ≠ k) : spatialScore p.1 (x j) p.2 = 1/q.2.2 := by
    apply mul_left_cancel₀ (show (w j : ℝ) ≠ 0 by exact_mod_cast (hw j).ne')
    rw [show (w j : ℝ) * (1/q.2.2) = (w j : ℝ)/q.2.2 by ring]
    have hLval : L p' x = weightedLog w p x := rfl
    rw [hqrew,reverse_eq_weighted] at heq
    have hvalue : L p' x = M q.2.2 x := hLval.trans heq
    have hLscore : D p' x (Pi.single j 1) = (w j : ℝ)*spatialScore p.1 (x j) p.2 :=
      sum_proj_single _ j
    rw [← hLscore]
    rcases hbound.eq_or_lt with hcon | hslack
    · have hsEq : x k-m = q.2.2 := by linarith
      have hmem : ((),x) ∈ T := ⟨by linarith, hlt⟩
      have hwin : UniqueAE.Winner T R x () :=
        ⟨hmem,fun u _ ↦ by cases u; exact le_rfl⟩
      have hval : L p' x = R () x := by
        change L p' x = AE3GEV.reverseLikelihood w x (m,x k-m)
        rw [hsEq]
        exact hvalue
      have hde := congrArg (fun f : A →L[ℝ] ℝ ↦ f (Pi.single j 1)) (hTx p' () hpw hwin hval)
      have hder := reverse_held_location_contact_hasDeriv w k m x hmem.1
      rw [hde,show C () x = fderiv ℝ (R ()) x from hder.fderiv.symm]
      simpa only [R,hsEq] using reverse_held_location_contact_coordinate w hj m x hmem.1
    · have hmem : (q.2.2,x) ∈ V := by
        refine ⟨hqs,fun i ↦ ?_⟩
        by_cases hi : i = k
        · simpa [hi] using hslack
        · exact (hlt i hi).trans hslack
      have hwin : UniqueAE.Winner V M x q.2.2 := by
        refine ⟨hmem,fun s hz ↦ ?_⟩
        have hfeas : (-1,m,s) ∈ EVGEV.domain x := by
          refine ⟨by norm_num,hz.1,fun i ↦ ?_⟩
          simp only [ite_true,GEV.supportArg,neg_mul,one_mul]
          have hh := (div_lt_iff₀ hz.1).mpr (show x i-m < 1*s by linarith [hz.2 i])
          linarith
        have hbnd := hm (show (-1,m,s) ∈ EVGEV.domain x ∩ {r | r.2.1 = m} from
          ⟨hfeas,rfl⟩)
        change weightedLog w (-1,m,s) x ≤ weightedLog w p x at hbnd
        rw [reverse_eq_weighted] at hbnd
        exact hbnd.trans hvalue.le
      have hde := congrArg (fun f : A →L[ℝ] ℝ ↦ f (Pi.single j 1))
        (hVx p' q.2.2 hpw hwin hvalue)
      rw [hde]
      exact sum_proj_single _ j
  let a : Fin n := ⟨0,by omega⟩
  let b : Fin n := ⟨1,by omega⟩
  let c : Fin n := ⟨2,by omega⟩
  have hvalid (j : Fin n) : 0 < GEV.supportArg p.1 (x j) p.2 := hpw.1.2.2 j
  apply reverse_score_separation hshape hqs hp.2.1
    (horder a b (by change (0 : ℕ) < 1; omega)) (horder b c (by change (1 : ℕ) < 2; omega))
    (hvalid a) (hvalid b) (hvalid c)
  exact ⟨hscore a (by intro h; have hh := congrArg Fin.val h; dsimp [a,k] at hh; omega),
    hscore b (by intro h; have hh := congrArg Fin.val h; dsimp [b,k] at hh; omega),
    hscore c (by intro h; have hh := congrArg Fin.val h; dsimp [c,k] at hh; omega)⟩

private def endpoint (p : EVGEV.Parameters) : ℝ := p.2.1-p.2.2/p.1

private def direction (ξ : ℝ) : ℝ := if 0 < ξ then 1 else -1

private def endpointRate (p : EVGEV.Parameters) : ℝ := p.1*direction p.1/p.2.2

private theorem endpoint_rate_pos {p : EVGEV.Parameters} (hs : 0 < p.2.2) (hn : p.1 ≠ 0) :
    0 < endpointRate p := by
  unfold endpointRate direction
  split_ifs with h
  · simpa using div_pos h hs
  · simpa using div_pos (neg_pos.mpr (lt_of_le_of_ne (le_of_not_gt h) hn)) hs

private theorem support_eq_endpoint {p : EVGEV.Parameters} (hs : 0 < p.2.2)
    (hn : p.1 ≠ 0) (x : ℝ) :
    GEV.supportArg p.1 x p.2 = (p.1/p.2.2)*(x-endpoint p) := by
  unfold GEV.supportArg endpoint
  field_simp [hs.ne',hn]
  ring

private theorem support_at_distance {p : EVGEV.Parameters} (hs : 0 < p.2.2)
    (hn : p.1 ≠ 0) (u : ℝ) :
    GEV.supportArg p.1 (endpoint p+direction p.1*u) p.2 = endpointRate p*u := by
  rw [support_eq_endpoint hs hn]
  unfold endpointRate
  ring

private theorem scaled_score {p : EVGEV.Parameters} (hs : 0 < p.2.2)
    (hn : p.1 ≠ 0) {u : ℝ} (hu : 0 < u) :
    (direction p.1*u) * spatialScore p.1 (endpoint p+direction p.1*u) p.2 =
      ((endpointRate p*u)^(-1/p.1)-(1+p.1))/p.1 := by
  have hc := endpoint_rate_pos hs hn
  have hd : direction p.1 ≠ 0 := by unfold direction; split <;> norm_num
  rw [spatialScore,ite_eq_right hn,support_at_distance hs hn]
  have he : p.2.2*(endpointRate p*u) = p.1*direction p.1*u := by
    unfold endpointRate
    field_simp
  rw [he]
  field_simp [hn,hd,hu.ne']

private theorem cannot_cross_endpoint {p q : EVGEV.Parameters}
    (hsp : 0 < p.2.2) (hsq : 0 < q.2.2) (hn : p.1 ≠ 0) (hp : -1 < p.1)
    (h : ∀ x, 0 < GEV.supportArg p.1 x p.2 → 0 < GEV.supportArg q.1 x q.2 →
      spatialScore p.1 x p.2 = spatialScore q.1 x q.2) :
    ¬ 0 < GEV.supportArg q.1 (endpoint p) q.2 := by
  intro hq
  let X : ℝ → ℝ := fun u ↦ endpoint p + direction p.1*u
  let F := 𝓝[>] (0 : ℝ)
  have hu : ∀ᶠ u in F, 0 < u := self_mem_nhdsWithin
  have hN : F ≤ 𝓝 (0 : ℝ) := nhdsWithin_le_nhds
  have hXc : Continuous X := by unfold X; fun_prop
  have hX₀ : X 0 = endpoint p := by simp [X]
  have hXt : Tendsto X F (𝓝 (endpoint p)) := by
    rw [← hX₀]
    exact hXc.continuousAt.tendsto.mono_left hN
  have harg : Continuous (fun x ↦ GEV.supportArg q.1 x q.2) := by
    unfold GEV.supportArg
    fun_prop
  have hqnear : ∀ᶠ u in F, 0 < GEV.supportArg q.1 (X u) q.2 :=
    (harg.continuousAt.tendsto.comp hXt).eventually (Ioi_mem_nhds hq)
  have hqScore : ContinuousAt (fun x ↦ spatialScore q.1 x q.2) (endpoint p) := by
    have hc := spatialScore_continuousAt (ξ := q.1) (m := q.2.1) (s := q.2.2) hsq hq
    let M : ℝ → EVGEV.Parameters × ℝ := fun x ↦ (q,x)
    have hm : Continuous M := by unfold M; fun_prop
    exact ContinuousAt.comp' (f := M) (x := endpoint p) hc hm.continuousAt
  have hgn : Tendsto (fun u ↦ direction p.1*u) F (𝓝 0) := by
    have hc : Continuous (fun u : ℝ ↦ direction p.1*u) := by fun_prop
    simpa only [mul_zero] using hc.continuousAt.tendsto.mono_left hN
  have hzero : Tendsto (fun u ↦ (direction p.1*u) * spatialScore q.1 (X u) q.2) F (𝓝 0) := by
    simpa only [zero_mul,Function.comp_apply] using hgn.mul (hqScore.tendsto.comp hXt)
  let c := endpointRate p
  have hc : 0 < c := endpoint_rate_pos hsp hn
  have hpow0 : Tendsto (fun u ↦ c*u) F (𝓝 (0 : ℝ)) := by
    have hc' : Continuous (fun u : ℝ ↦ c*u) := by fun_prop
    simpa only [mul_zero] using hc'.continuousAt.tendsto.mono_left hN
  have hzero' : Tendsto (fun u ↦ ((c*u)^(-1/p.1)-(1+p.1))/p.1) F (𝓝 0) := by
    apply hzero.congr'
    filter_upwards [hu,hqnear] with u hu hqu
    have hu' : 0 < GEV.supportArg p.1 (X u) p.2 := by
      rw [show X u = endpoint p+direction p.1*u from rfl,support_at_distance hsp hn]
      exact mul_pos hc hu
    rw [← h (X u) hu' hqu]
    exact scaled_score hsp hn hu
  rcases lt_or_gt_of_ne hn with hneg | hpos
  · have he : 0 < -1/p.1 := div_pos_of_neg_of_neg (by norm_num) hneg
    have hlim : Tendsto (fun u ↦ (c*u)^(-1/p.1)) F (𝓝 (0 : ℝ)) := by
      simpa only [zero_rpow he.ne',Function.comp_def] using
        (continuousAt_rpow_const 0 (-1/p.1) (Or.inr he.le)).tendsto.comp hpow0
    have hl : Tendsto (fun u ↦ ((c*u)^(-1/p.1)-(1+p.1))/p.1) F
        (𝓝 (-(1+p.1)/p.1)) := by
      simpa only [zero_sub] using (hlim.sub_const (1+p.1)).div_const p.1
    have hEq := tendsto_nhds_unique hl hzero'
    exact (div_ne_zero (neg_ne_zero.mpr (by linarith : 1+p.1 ≠ 0)) hn) hEq
  · have he : -1/p.1 < 0 := div_neg_of_neg_of_pos (by norm_num) hpos
    have hGT : Tendsto (fun u ↦ c*u) F (𝓝[>] (0 : ℝ)) :=
      tendsto_nhdsWithin_iff.mpr ⟨hpow0,hu.mono fun u hu ↦ mul_pos hc hu⟩
    have hl := (tendsto_rpow_neg_nhdsGT_zero he).comp hGT
    have htop : Tendsto (fun u ↦ ((c*u)^(-1/p.1)-(1+p.1))/p.1) F atTop :=
      (tendsto_atTop_add_const_right _ (-(1+p.1)) hl).atTop_div_const hpos
    exact not_tendsto_atTop_of_tendsto_nhds hzero' htop

private theorem equal_endpoint_identifies {p q : EVGEV.Parameters}
    (hsp : 0 < p.2.2) (hsq : 0 < q.2.2) (hp : p.1 ≠ 0) (hq : q.1 ≠ 0)
    (he : endpoint p = endpoint q) (hd : direction p.1 = direction q.1)
    (h : ∀ x, 0 < GEV.supportArg p.1 x p.2 → 0 < GEV.supportArg q.1 x q.2 →
      spatialScore p.1 x p.2 = spatialScore q.1 x q.2) : p = q := by
  let F (r : EVGEV.Parameters) (u : ℝ) :=
    ((endpointRate r*u)^(-1/r.1)-(1+r.1))/r.1
  have hcp := endpoint_rate_pos hsp hp
  have hcq := endpoint_rate_pos hsq hq
  have heq (u : ℝ) (hu : 0 < u) : F p u = F q u := by
    rw [show F p u = _ from (scaled_score hsp hp hu).symm,
      show F q u = _ from (scaled_score hsq hq hu).symm, ← he, ← hd]
    congr 1
    apply h
    · rw [support_at_distance hsp hp]
      exact mul_pos hcp hu
    · rw [he,hd,support_at_distance hsq hq]
      exact mul_pos hcq hu
  let a (r : EVGEV.Parameters) := -1/r.1
  let K (r : EVGEV.Parameters) := (endpointRate r)^(a r) * a r / r.1
  have hder (r : EVGEV.Parameters) (hr : r.1 ≠ 0) (hc : 0 < endpointRate r)
      (u : ℝ) (hu : 0 < u) :
      HasDerivAt (F r) (K r * u^(a r-1)) u := by
    have hl := hasDerivAt_rpow_const (x := u) (p := a r) (Or.inl hu.ne')
    have hz := ((hl.const_mul ((endpointRate r)^(a r))).sub_const (1+r.1)).div_const r.1
    have hev : (fun t ↦ ((endpointRate r)^(a r)*t^(a r)-(1+r.1))/r.1) =ᶠ[𝓝 u] F r := by
      filter_upwards [Ioi_mem_nhds hu] with t ht
      simp only [F,a,mul_rpow hc.le (show 0 ≤ t from ht.le)]
    have hz' := hz.congr_of_eventuallyEq hev.symm
    convert hz' using 1
    dsimp [K]
    ring
  have hde (u : ℝ) (hu : 0 < u) : K p*u^(a p-1) = K q*u^(a q-1) := by
    have he' : F p =ᶠ[𝓝 u] F q := by
      filter_upwards [Ioi_mem_nhds hu] with t ht
      exact heq t ht
    exact ((hder p hp hcp u hu).congr_of_eventuallyEq he'.symm).unique (hder q hq hcq u hu)
  have hK : K p = K q := by simpa using hde 1 one_pos
  have hnK : K p ≠ 0 := div_ne_zero (mul_ne_zero (rpow_pos_of_pos hcp _).ne'
    (div_ne_zero (by norm_num) hp)) hp
  have ha : a p = a q := by
    have ht := hde 2 (by norm_num)
    rw [← hK] at ht
    have hr := mul_left_cancel₀ hnK ht
    have hh : a p-1 = a q-1 := (rpow_right_inj (by norm_num : (0 : ℝ) < 2)
      (by norm_num : (2 : ℝ) ≠ 1)).mp hr
    linarith
  have hξ : p.1 = q.1 := by
    dsimp [a] at ha
    have h' := (div_eq_div_iff hp hq).mp ha
    linarith
  have hrate : endpointRate p = endpointRate q := by
    have hK' := hK
    change (endpointRate p)^(a p) * a p / p.1 = (endpointRate q)^(a q) * a q / q.1 at hK'
    rw [← hξ,← ha] at hK'
    have hf := mul_right_cancel₀ (show a p ≠ 0 from div_ne_zero (by norm_num) hp)
      ((div_left_inj₀ hp).mp hK')
    exact (rpow_left_inj hcp.le hcq.le (div_ne_zero (by norm_num) hp)).mp hf
  have hs : p.2.2 = q.2.2 := by
    unfold endpointRate at hrate
    rw [← hξ] at hrate
    have heq := (div_eq_div_iff hsp.ne' hsq.ne').mp hrate
    have hD : direction p.1 ≠ 0 := by unfold direction; split <;> norm_num
    exact (mul_left_cancel₀ (mul_ne_zero hp hD) heq).symm
  have hm : p.2.1 = q.2.1 := by
    unfold endpoint at he
    rw [← hξ,← hs] at he
    linarith
  exact Prod.ext hξ (Prod.ext hm hs)


private theorem support_pos_iff {p : EVGEV.Parameters} (hs : 0 < p.2.2)
    (hξ : 0 < p.1) (x : ℝ) :
    0 < GEV.supportArg p.1 x p.2 ↔ endpoint p < x := by
  rw [support_eq_endpoint hs hξ.ne',mul_pos_iff_of_pos_left (div_pos hξ hs),sub_pos]

private theorem support_neg_iff {p : EVGEV.Parameters} (hs : 0 < p.2.2)
    (hξ : p.1 < 0) (x : ℝ) :
    0 < GEV.supportArg p.1 x p.2 ↔ x < endpoint p := by
  rw [support_eq_endpoint hs hξ.ne,mul_pos_iff]
  have hd := div_neg_of_neg_of_pos hξ hs
  simp only [not_lt.mpr hd.le,false_and,false_or,hd,true_and,sub_neg]

private theorem gumbel_score_limit (m : ℝ) {s : ℝ} (hs : 0 < s) :
    Tendsto (fun x ↦ spatialScore 0 x (m,s)) atTop (𝓝 (-1/s)) := by
  have ht : Tendsto (fun x : ℝ ↦ -((x-m)/s)) atTop atBot := by
    have ht' : Tendsto (fun x : ℝ ↦ x-m) atTop atTop :=
      tendsto_atTop_add_const_right atTop (-m) tendsto_id
    exact tendsto_neg_atTop_atBot.comp (ht'.atTop_div_const hs)
  have he := tendsto_exp_atBot.comp ht
  simpa only [Function.comp_apply, spatialScore,ite_true,zero_sub] using
    (he.sub_const 1).div_const s

/-- Two strict fitted GEV members with overlapping support and identical
spatial scores there have identical physical parameters. -/
theorem strict_score_identifies {p q : EVGEV.Parameters}
    (hp : -1 < p.1) (hq : -1 < q.1) (hsp : 0 < p.2.2) (hsq : 0 < q.2.2)
    (hoverlap : ∃ x, 0 < GEV.supportArg p.1 x p.2 ∧ 0 < GEV.supportArg q.1 x q.2)
    (h : ∀ x, 0 < GEV.supportArg p.1 x p.2 → 0 < GEV.supportArg q.1 x q.2 →
      spatialScore p.1 x p.2 = spatialScore q.1 x q.2) : p = q := by
  by_cases hp₀ : p.1 = 0
  · by_cases hq₀ : q.1 = 0
    · have H (x : ℝ) : spatialScore 0 x p.2 = spatialScore 0 x q.2 := by
        simpa only [hp₀,hq₀] using h x
          (by simp [hp₀,GEV.supportArg]) (by simp [hq₀,GEV.supportArg])
      have hEq := tendsto_nhds_unique_of_eventuallyEq
        (gumbel_score_limit p.2.1 hsp) (gumbel_score_limit q.2.1 hsq)
        (Filter.Eventually.of_forall H)
      have hscale : p.2.2 = q.2.2 := by
        have hh := (div_eq_div_iff hsp.ne' hsq.ne').mp hEq
        linarith
      have hzero := H 0
      simp only [spatialScore,ite_true] at hzero
      rw [← hscale] at hzero
      have hdv := (div_left_inj₀ hsp.ne').mp hzero
      have he : exp (-((0-p.2.1)/p.2.2)) = exp (-((0-q.2.1)/p.2.2)) := by linarith
      have he' := neg_injective (exp_injective he)
      have he'' := (div_left_inj₀ hsp.ne').mp he'
      exact Prod.ext (hp₀.trans hq₀.symm) (Prod.ext (by linarith) hscale)
    · exact (cannot_cross_endpoint hsq hsp hq₀ hq
        (fun t ht hu ↦ (h t hu ht).symm) (by simp [hp₀,GEV.supportArg])).elim
  · by_cases hq₀ : q.1 = 0
    · exact (cannot_cross_endpoint hsp hsq hp₀ hp h (by simp [hq₀,GEV.supportArg])).elim
    · have ep := cannot_cross_endpoint hsp hsq hp₀ hp h
      have eq := cannot_cross_endpoint hsq hsp hq₀ hq (fun t ht hu ↦ (h t hu ht).symm)
      rcases lt_or_gt_of_ne hp₀ with hpn | hpp <;>
        rcases lt_or_gt_of_ne hq₀ with hqn | hqp
      · rw [support_neg_iff hsq hqn] at ep
        rw [support_neg_iff hsp hpn] at eq
        exact equal_endpoint_identifies hsp hsq hp₀ hq₀
          (le_antisymm (le_of_not_gt eq) (le_of_not_gt ep))
          (by simp [direction,hpn.not_gt,hqn.not_gt]) h
      · obtain ⟨x,hx,hy⟩ := hoverlap
        rw [support_neg_iff hsp hpn] at hx
        rw [support_pos_iff hsq hqp] at hy ep
        exact (ep (hy.trans hx)).elim
      · obtain ⟨x,hx,hy⟩ := hoverlap
        rw [support_pos_iff hsp hpp] at hx eq
        rw [support_neg_iff hsq hqn] at hy
        exact (eq (hx.trans hy)).elim
      · rw [support_pos_iff hsq hqp] at ep
        rw [support_pos_iff hsp hpp] at eq
        exact equal_endpoint_identifies hsp hsq hp₀ hq₀
          (le_antisymm (le_of_not_gt ep) (le_of_not_gt eq))
          (by simp [direction,hpp,hqp]) h


private theorem support_convex {p : EVGEV.Parameters} (hs : 0 < p.2.2) :
    Convex ℝ {t | 0 < GEV.supportArg p.1 t p.2} := by
  rcases lt_trichotomy p.1 0 with h | h | h
  · have he : {t | 0 < GEV.supportArg p.1 t p.2} = Iio (endpoint p) := by
      ext t
      exact support_neg_iff hs h t
    rw [he]
    exact convex_Iio _
  · have he : {t | 0 < GEV.supportArg p.1 t p.2} = univ := by
      ext t
      simp [h,GEV.supportArg]
    rw [he]
    exact convex_univ
  · have he : {t | 0 < GEV.supportArg p.1 t p.2} = Ioi (endpoint p) := by
      ext t
      exact support_pos_iff hs h t
    rw [he]
    exact convex_Ioi _

private theorem ae_no_strict_height_tie {d n : ℕ} (hn : d+d < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (H : Set EVGEV.Parameters)
    (decode : (Fin d → ℝ) → EVGEV.Parameters)
    (hdec : ∀ a, AnalyticAt ℝ decode a)
    (himage : range decode = {p | p.1 ≤ 1 ∧ p ∈ H}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p ∈ EVGEV.domain x ∩ H, ∀ q ∈ EVGEV.domain x ∩ H, -1 < p.1 → -1 < q.1 →
      IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
      IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) q → p = q := by
  let P := Fin d → ℝ
  let U : Set (P × ℝ) := {z | -1 < (decode z.1).1 ∧ 0 < (decode z.1).2.2 ∧
    0 < GEV.supportArg (decode z.1).1 z.2 (decode z.1).2}
  let f (z : P × ℝ) := EVGEV.logCell (decode z.1).1 z.2 (decode z.1).2
  let g (z : P × ℝ) := spatialScore (decode z.1).1 z.2 (decode z.1).2
  have hU : IsOpen U := by
    rw [isOpen_iff_mem_nhds]
    intro z hz
    have h : ContinuousAt (fun u : P × ℝ ↦ decode u.1) z :=
      ((hdec z.1).comp (x := z) analyticAt_fst).continuousAt
    have hsup : ContinuousAt (fun u : P × ℝ ↦ GEV.supportArg (decode u.1).1 u.2
        (decode u.1).2) z := by
      unfold GEV.supportArg
      exact continuousAt_const.add (h.fst.mul
        ((continuousAt_snd.sub h.snd.fst).div h.snd.snd hz.2.1.ne'))
    filter_upwards [h.fst (Ioi_mem_nhds hz.1), h.snd.snd (Ioi_mem_nhds hz.2.1),
      hsup (Ioi_mem_nhds hz.2.2)] with u hu hs ht
    exact ⟨hu,hs,ht⟩
  have hM (z : P × ℝ) :
      AnalyticAt ℝ (fun u : P × ℝ ↦ (decode u.1,u.2)) z :=
    ((hdec z.1).comp (x := z) analyticAt_fst).prod analyticAt_snd
  have hf : ContinuousOn f U := by
    intro z hz
    let M (u : P × ℝ) : ℝ × ℝ × ℝ × ℝ :=
      ((decode u.1).1,(decode u.1).2.1,(decode u.1).2.2,u.2)
    have hm : AnalyticAt ℝ M z := by
      have h := (hdec z.1).comp (x := z) analyticAt_fst
      exact (analyticAt_fst.comp h).prod
        ((analyticAt_fst.comp (analyticAt_snd.comp h)).prod
          ((analyticAt_snd.comp (analyticAt_snd.comp h)).prod analyticAt_snd))
    have ha := (logCell_analytic hz.2.1 hz.2.2).comp (f := M) (x := z) hm
    exact ha.continuousAt.continuousWithinAt
  have hg : AnalyticOnNhd ℝ g U := by
    intro z hz
    have ha : AnalyticAt ℝ (fun y : EVGEV.Parameters × ℝ ↦ spatialScore y.1.1 y.2 y.1.2)
        (decode z.1,z.2) := spatialScore_analyticAt hz.2.1 hz.2.2
    exact ha.comp (x := z) (hM z)
  have hconn (a b : P) : IsPreconnected {t | (a,t) ∈ U ∧ (b,t) ∈ U} := by
    by_cases hp : (-1 < (decode a).1 ∧ 0 < (decode a).2.2) ∧
        (-1 < (decode b).1 ∧ 0 < (decode b).2.2)
    · have he : {t | (a,t) ∈ U ∧ (b,t) ∈ U} =
          {t | 0 < GEV.supportArg (decode a).1 t (decode a).2} ∩
            {t | 0 < GEV.supportArg (decode b).1 t (decode b).2} := by
        ext t
        simp [U,hp.1.1,hp.1.2,hp.2.1,hp.2.2]
      rw [he]
      exact ((support_convex hp.1.2).inter (support_convex hp.2.2)).isPreconnected
    · have he : {t | (a,t) ∈ U ∧ (b,t) ∈ U} = ∅ := by
        ext t
        exact ⟨fun h ↦ (hp ⟨⟨h.1.1,h.1.2.1⟩,⟨h.2.1,h.2.2.1⟩⟩).elim,
          fun h ↦ h.elim⟩
      rw [he]
      exact isPreconnected_empty
  have hsep (a b : P) (h : decode a ≠ decode b)
      (hex : ∃ t, (a,t) ∈ U ∧ (b,t) ∈ U) :
      ∃ t, (a,t) ∈ U ∧ (b,t) ∈ U ∧ g (a,t) ≠ g (b,t) := by
    obtain ⟨t,hp,hq⟩ := hex
    by_contra! he
    exact h (strict_score_identifies hp.1 hq.1 hp.2.1 hq.2.1 ⟨t,hp.2.2,hq.2.2⟩
      (fun x hx hy ↦ he x ⟨hp.1,hp.2.1,hx⟩ ⟨hq.1,hq.2.1,hy⟩))
  have hae := AE3WeightedChart.ae_unique_class_of_analytic_score hn hU hf hg
    (c := fun _ ↦ 0) continuousOn_const
    (fun a t ht ↦ cell_deriv ht.2.1 ht.2.2) hconn decode hsep w hw
  have hEq (a : P) (x : Fin n → ℝ) :
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w a x = weightedLog w (decode a) x := by
    simp [AE3WeightedChart.likelihood,weightedLog,f]
  filter_upwards [hae] with x hx p hp q hq hpa hqa hm hn'
  have lift (r : EVGEV.Parameters) (hr : r ∈ EVGEV.domain x ∩ H) (hr' : -1 < r.1)
      (hw : IsMaxOn (fun v ↦ weightedLog w v x) (EVGEV.domain x ∩ H) r) :
      ∃ a : P, decode a = r ∧ UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x a := by
    have hmem : r ∈ range decode := by rw [himage]; exact ⟨hr.1.1.2,hr.2⟩
    obtain ⟨a,ha⟩ := hmem
    refine ⟨a,ha,fun i ↦ ?_,fun b hb ↦ ?_⟩
    · change -1 < (decode a).1 ∧ 0 < (decode a).2.2 ∧
        0 < GEV.supportArg (decode a).1 (x i) (decode a).2
      rw [ha]
      exact ⟨hr',hr.1.2.1,by simpa [hr'.ne'] using hr.1.2.2 i⟩
    · have hmem : decode b ∈ {p | p.1 ≤ 1 ∧ p ∈ H} := by
        rw [← himage]
        exact mem_range_self b
      let j : Fin n := ⟨0,by omega⟩
      have hshape : -1 < (decode b).1 := (hb j).1
      have hbs : 0 < (decode b).2.2 := (hb j).2.1
      rw [hEq,hEq,ha]
      exact hw ⟨⟨⟨hshape.le,hmem.1⟩,hbs,
        fun i ↦ by simpa [hshape.ne'] using (hb i).2.2⟩,hmem.2⟩
  obtain ⟨a,rfl,ha⟩ := lift p hp hpa hm
  obtain ⟨b,rfl,hb⟩ := lift q hq hqa hn'
  exact hx a b ha hb


private theorem reverse_fitted {n : ℕ} {x : Fin n → ℝ} {p : ℝ × ℝ} :
    (-1,p) ∈ EVGEV.domain x ↔ p ∈ AE3GEV.reverseDomain x := by
  change ((-1 : ℝ) ∈ Icc (-1 : ℝ) 1 ∧ p ∈ GEV.domain x (-1)) ↔ _
  rw [and_iff_right (by norm_num)]
  change (0 < p.2 ∧ ∀ i, if (-1 : ℝ) = -1 then 0 ≤ GEV.supportArg (-1) (x i) p
    else 0 < GEV.supportArg (-1) (x i) p) ↔ (0 < p.2 ∧ ∀ i, x i ≤ p.1+p.2)
  simp only [ite_true,GEV.supportArg,neg_mul,one_mul]
  refine and_congr_right fun hs ↦ forall_congr' fun i ↦ ?_
  constructor
  · intro h
    have ht : (x i-p.1)/p.2 ≤ 1 := by linarith
    have ht' := (div_le_iff₀ hs).mp ht
    linarith
  · intro h
    have ht : (x i-p.1)/p.2 ≤ 1 := (div_le_iff₀ hs).mpr (by linarith)
    linarith

private theorem ae_weighted_unique {d n : ℕ} (hn : d+d < n) (h4 : 4 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (H : Set EVGEV.Parameters)
    (decode : (Fin d → ℝ) → EVGEV.Parameters) (hdec : ∀ a, AnalyticAt ℝ decode a)
    (himage : range decode = {p | p.1 ≤ 1 ∧ p ∈ H})
    (hmixed : ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters, p ∈ EVGEV.domain x ∩ H → q ∈ EVGEV.domain x ∩ H →
      -1 < p.1 → q.1 = -1 → IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
      weightedLog w p x ≠ weightedLog w q x)
    (hrev : ∀ x : Fin n → ℝ, ∀ i j : Fin n, (∀ k, x k ≤ x i) → x j < x i →
      let T := {r : ℝ × ℝ | (-1,r) ∈ H ∧ r ∈ AE3GEV.reverseDomain x}
      ∀ a ∈ T, ∀ b ∈ T, IsMaxOn (AE3GEV.reverseLikelihood w x) T a →
        IsMaxOn (AE3GEV.reverseLikelihood w x) T b → a = b) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      ∀ p ∈ EVGEV.domain x ∩ H, ∀ q ∈ EVGEV.domain x ∩ H,
      IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
      IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) q → p = q := by
  filter_upwards [ae_no_strict_height_tie hn w hw H decode hdec himage,hmixed]
    with x hstrict hmixed' horder p hp q hq hpm hqm
  have heq : weightedLog w p x = weightedLog w q x := le_antisymm (hqm hp) (hpm hq)
  rcases (show -1 ≤ p.1 from hp.1.1.1).eq_or_lt with hpr | hps <;>
    rcases (show -1 ≤ q.1 from hq.1.1.1).eq_or_lt with hqr | hqs
  · let i : Fin n := ⟨n-1,by omega⟩
    let j : Fin n := ⟨0,by omega⟩
    have hi (k : Fin n) : x k ≤ x i := by
      have h : k ≤ i := by change k.val ≤ n-1; omega
      rcases h.eq_or_lt with rfl | h
      · rfl
      · exact (horder k i h).le
    have hj : x j < x i := horder j i (by change 0 < n-1; omega)
    let T := {r : ℝ × ℝ | (-1,r) ∈ H ∧ r ∈ AE3GEV.reverseDomain x}
    have winner (r : EVGEV.Parameters) (hr : r ∈ EVGEV.domain x ∩ H) (hs : r.1 = -1)
        (hm : IsMaxOn (fun v ↦ weightedLog w v x) (EVGEV.domain x ∩ H) r) :
        r.2 ∈ T ∧ IsMaxOn (AE3GEV.reverseLikelihood w x) T r.2 := by
      have hr' : r = (-1,r.2) := Prod.ext hs rfl
      refine ⟨⟨hr' ▸ hr.2,reverse_fitted.mp (hr' ▸ hr.1)⟩,fun a ha ↦ ?_⟩
      have h := hm (show (-1,a) ∈ EVGEV.domain x ∩ H from
        ⟨reverse_fitted.mpr ha.2,ha.1⟩)
      change weightedLog w (-1,a) x ≤ weightedLog w r x at h
      rw [hr',reverse_eq_weighted,reverse_eq_weighted] at h
      exact h
    obtain ⟨hab,ham⟩ := winner p hp hpr.symm hpm
    obtain ⟨hbb,hbm⟩ := winner q hq hqr.symm hqm
    exact Prod.ext (hpr.symm.trans hqr) (hrev x i j hi hj p.2 hab q.2 hbb ham hbm)
  · exact (hmixed' horder q p hq hp hqs hpr.symm hqm heq.symm).elim
  · exact (hmixed' horder p q hp hq hps hqr.symm hpm heq).elim
  · exact hstrict p hp q hq hps hqs hpm hqm

private theorem restricted_reverse_unique_all {n : ℕ} (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) (i j : Fin n) (hi : ∀ k, x k ≤ x i) (hj : x j < x i)
    (a b : ℝ × ℝ) (ha : a ∈ AE3GEV.reverseDomain x) (hb : b ∈ AE3GEV.reverseDomain x)
    (ham : IsMaxOn (AE3GEV.reverseLikelihood w x) (AE3GEV.reverseDomain x) a)
    (hbm : IsMaxOn (AE3GEV.reverseLikelihood w x) (AE3GEV.reverseDomain x) b) : a = b := by
  obtain ⟨_,_,hu⟩ := AE3GEV.reverse_all_free_unique w hw x i j hi hj
  exact (hu a ⟨ha,ham⟩).trans (hu b ⟨hb,hbm⟩).symm

private theorem reverse_unique_location {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m : ℝ) (x : Fin n → ℝ) (i j : Fin n) (hi : ∀ k, x k ≤ x i) (hj : x j < x i)
    (a b : ℝ × ℝ) (ha : a.1 = m ∧ a ∈ AE3GEV.reverseDomain x)
    (hb : b.1 = m ∧ b ∈ AE3GEV.reverseDomain x)
    (ham : IsMaxOn (AE3GEV.reverseLikelihood w x)
      {q | q.1 = m ∧ q ∈ AE3GEV.reverseDomain x} a)
    (hbm : IsMaxOn (AE3GEV.reverseLikelihood w x)
      {q | q.1 = m ∧ q ∈ AE3GEV.reverseDomain x} b) : a = b := by
  obtain ⟨_,_,hu⟩ := AE3GEV.reverse_held_mu_unique w hw x i j hi hj m
  have ha' : a = (m,a.2) := Prod.ext ha.1 rfl
  have hb' : b = (m,b.2) := Prod.ext hb.1 rfl
  have hm (r : ℝ × ℝ) (hr : r = (m,r.2)) (hf : r ∈ AE3GEV.reverseDomain x)
      (hmax : IsMaxOn (AE3GEV.reverseLikelihood w x)
        {q | q.1 = m ∧ q ∈ AE3GEV.reverseDomain x} r) :=
    hu r.2 ⟨hr ▸ hf,fun s hs ↦ by
      have hh := hmax (show (m,s) ∈ {q | q.1 = m ∧ q ∈ AE3GEV.reverseDomain x}
        from ⟨rfl,hs⟩)
      change AE3GEV.reverseLikelihood w x (m,s) ≤ AE3GEV.reverseLikelihood w x r at hh
      change AE3GEV.reverseLikelihood w x (m,s) ≤ AE3GEV.reverseLikelihood w x (m,r.2)
      rwa [← hr]⟩
  exact Prod.ext (ha.1.trans hb.1.symm)
    ((hm a ha' ha.2 ham).trans (hm b hb' hb.2 hbm).symm)

private theorem reverse_unique_scale {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} (hs : 0 < s) (x : Fin n → ℝ) (i : Fin n) (hi : ∀ k, x k ≤ x i)
    (a b : ℝ × ℝ) (ha : a.2 = s ∧ a ∈ AE3GEV.reverseDomain x)
    (hb : b.2 = s ∧ b ∈ AE3GEV.reverseDomain x)
    (ham : IsMaxOn (AE3GEV.reverseLikelihood w x)
      {q | q.2 = s ∧ q ∈ AE3GEV.reverseDomain x} a)
    (hbm : IsMaxOn (AE3GEV.reverseLikelihood w x)
      {q | q.2 = s ∧ q ∈ AE3GEV.reverseDomain x} b) : a = b := by
  obtain ⟨_,_,hu⟩ := AE3GEV.reverse_held_sigma_unique w hw x i hi hs
  have ha' : a = (a.1,s) := Prod.ext rfl ha.1
  have hb' : b = (b.1,s) := Prod.ext rfl hb.1
  have hm (r : ℝ × ℝ) (hr : r = (r.1,s)) (hf : r ∈ AE3GEV.reverseDomain x)
      (hmax : IsMaxOn (AE3GEV.reverseLikelihood w x)
        {q | q.2 = s ∧ q ∈ AE3GEV.reverseDomain x} r) :=
    hu r.1 ⟨hr ▸ hf,fun a ha ↦ by
      have hh := hmax (show (a,s) ∈ {q | q.2 = s ∧ q ∈ AE3GEV.reverseDomain x}
        from ⟨rfl,ha⟩)
      change AE3GEV.reverseLikelihood w x (a,s) ≤ AE3GEV.reverseLikelihood w x r at hh
      change AE3GEV.reverseLikelihood w x (a,s) ≤ AE3GEV.reverseLikelihood w x (r.1,s)
      rwa [← hr]⟩
  exact Prod.ext ((hm a ha' ha.2 ham).trans (hm b hb' hb.2 hbm).symm)
    (ha.1.trans hb.1.symm)


private theorem analytic_coordinate {d : ℕ} (i : Fin d) (a : Fin d → ℝ) :
    AnalyticAt ℝ (fun b : Fin d → ℝ ↦ b i) a :=
  (proj i : (Fin d → ℝ) →L[ℝ] ℝ).analyticAt a

private theorem expanded_domain {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) (p : EVGEV.Parameters) :
    p ∈ EVGEV.domain (AE5Lomax.expanded w x) ↔ p ∈ EVGEV.domain x := by
  classical
  let P (t : ℝ) := if p.1 = -1 then 0 ≤ GEV.supportArg p.1 t p.2
    else 0 < GEV.supportArg p.1 t p.2
  have h := (AE6Counts.exists_expanded_iff hw x (fun t ↦ ¬ P t)).not
  push Not at h
  change (p.1 ∈ Icc (-1 : ℝ) 1 ∧ 0 < p.2.2 ∧ ∀ i, P (AE5Lomax.expanded w x i)) ↔
    (p.1 ∈ Icc (-1 : ℝ) 1 ∧ 0 < p.2.2 ∧ ∀ i, P (x i))
  rw [h]

private theorem expanded_log {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (p : EVGEV.Parameters) :
    GEV.logLik (AE5Lomax.expanded w x) p.1 p.2 = weightedLog w p x :=
  AE6Counts.sum_expanded w x (fun t ↦ EVGEV.logCell p.1 t p.2)

private theorem expanded_max {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) (I : Set EVGEV.Parameters) (p : EVGEV.Parameters) :
    (p ∈ EVGEV.domain (AE5Lomax.expanded w x) ∩ I ∧
      IsMaxOn (fun q ↦ GEV.logLik (AE5Lomax.expanded w x) q.1 q.2)
        (EVGEV.domain (AE5Lomax.expanded w x) ∩ I) p) ↔
    (p ∈ EVGEV.domain x ∩ I ∧ IsMaxOn (fun q ↦ weightedLog w q x) (EVGEV.domain x ∩ I) p) := by
  have he : EVGEV.domain (AE5Lomax.expanded w x) = EVGEV.domain x :=
    Set.ext (expanded_domain w hw x)
  simp only [he,expanded_log]

/-- On each positively weighted ordered chamber with seven or more levels,
the entire fitted GEV likelihood has at most one winner almost everywhere.
Pointwise attainment is given by the minimum-count criterion. -/
theorem all_free {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ EVGEV.domain y, IsMaxOn L (EVGEV.domain y) p) →
        ∃! p, p ∈ EVGEV.domain y ∧ IsMaxOn L (EVGEV.domain y) p) ∧
    (∀ (x : Fin n → ℝ) (m : ℝ),
      let y := AE5Lomax.expanded w x
      (∀ i, m ≤ y i) → (∃ i, y i = m) →
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      (∃ q ∈ EVGEV.domain y, IsMaxOn (fun r ↦ GEV.logLik y r.1 r.2) (EVGEV.domain y) q) ↔
        2*k < Fintype.card (Σ i, Fin (w i)) ∨
          (Fintype.card (Σ i, Fin (w i)) = 2*k ∧ ∃ d > 0, ∀ i, m < y i → y i-m=d)) := by
  refine ⟨?_,fun x m hm hz ↦ EVGEV.all_free_criterion (AE6Counts.expanded_card_pos hw hn) hm hz⟩
  intro h7
  let decode (a : Fin 3 → ℝ) : EVGEV.Parameters := (1-(a 0)^2,a 1,a 2)
  have ha (a : Fin 3 → ℝ) : AnalyticAt ℝ decode a :=
    (analyticAt_const.sub ((analytic_coordinate 0 a).pow 2)).prod
      ((analytic_coordinate 1 a).prod (analytic_coordinate 2 a))
  have hi : range decode = {p | p.1 ≤ 1 ∧ p ∈ (univ : Set EVGEV.Parameters)} := by
    ext p
    constructor
    · rintro ⟨a,rfl⟩
      exact ⟨sub_le_self _ (sq_nonneg _),trivial⟩
    · intro h
      have hh : 0 ≤ 1-p.1 := sub_nonneg.mpr h.1
      exact ⟨![sqrt (1-p.1),p.2.1,p.2.2],by simp [decode,sq_sqrt hh]⟩
  have hmix := all_free_no_mixed_height_tie w hw
  have hmix' : ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters, p ∈ EVGEV.domain x ∩ univ → q ∈ EVGEV.domain x ∩ univ →
      -1 < p.1 → q.1 = -1 →
      IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ univ) p →
      weightedLog w p x ≠ weightedLog w q x := by
    filter_upwards [hmix] with x hx ho p q hp hq hsp hsq hm
    exact hx (by omega) ho p q hp.1 hq.1 hsp hsq (by simpa using hm)
  have hae := ae_weighted_unique (by omega : 3+3 < n) (by omega) w hw univ decode ha hi hmix'
    (fun x i j hi hj a ha b hb ham hbm ↦
      restricted_reverse_unique_all w hw x i j hi hj a b ha.2 hb.2
        (fun r hr ↦ ham ⟨trivial,hr⟩) (fun r hr ↦ hbm ⟨trivial,hr⟩))
  filter_upwards [hae] with x hx ho y L ⟨p,hp,hm⟩
  refine ⟨p,⟨hp,hm⟩,fun q ⟨hq,hqm⟩ ↦ ?_⟩
  have hp' := (expanded_max w hw x univ p).mp ⟨⟨hp,trivial⟩,by simpa using hm⟩
  have hq' := (expanded_max w hw x univ q).mp ⟨⟨hq,trivial⟩,by simpa using hqm⟩
  exact hx ho q hq'.1 p hp'.1 hq'.2 hp'.2

/-- With location held, all strict, slack, and contact branches share an
almost-everywhere singleton result at five levels. The same theorem
records the exact pointwise attainment criterion for the expanded sample. -/
theorem held_location {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.1 = m}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ S, IsMaxOn L S p) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      let S : Set (ℝ × ℝ) := {p | p.1 ∈ Icc (-1 : ℝ) 1 ∧ (m,p.2) ∈ GEV.domain y p.1}
      let L := fun p : ℝ × ℝ ↦ GEV.logLik y p.1 (m,p.2)
      (∃ p ∈ S, IsMaxOn L S p) ↔
        (∃ i, y i < m) ∨ 2*k < Fintype.card (Σ i, Fin (w i)) ∨
          ((∀ i, m ≤ y i) ∧ Fintype.card (Σ i, Fin (w i)) = 2*k ∧
            ∃ d > 0, ∀ i, m < y i → y i-m=d)) := by
  refine ⟨?_,fun x ↦ EVGEV.held_location_criterion (x := AE5Lomax.expanded w x)
    (AE6Counts.expanded_card_pos hw hn) m⟩
  intro h5
  let H : Set EVGEV.Parameters := {p | p.2.1=m}
  let decode (a : Fin 2 → ℝ) : EVGEV.Parameters := (1-(a 0)^2,m,a 1)
  have ha (a : Fin 2 → ℝ) : AnalyticAt ℝ decode a :=
    (analyticAt_const.sub ((analytic_coordinate 0 a).pow 2)).prod
      (analyticAt_const.prod (analytic_coordinate 1 a))
  have hi : range decode = {p | p.1 ≤ 1 ∧ p ∈ H} := by
    ext p
    constructor
    · rintro ⟨a,rfl⟩
      exact ⟨sub_le_self _ (sq_nonneg _),rfl⟩
    · intro h
      have hh : 0 ≤ 1-p.1 := sub_nonneg.mpr h.1
      exact ⟨![sqrt (1-p.1),p.2.2],Prod.ext (by simp [decode,sq_sqrt hh]) (Prod.ext h.2.symm rfl)⟩
  have hm := held_location_no_mixed_height_tie w hw m
  have hm' : ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters, p ∈ EVGEV.domain x ∩ H → q ∈ EVGEV.domain x ∩ H →
      -1 < p.1 → q.1 = -1 → IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
      weightedLog w p x ≠ weightedLog w q x := by
    filter_upwards [hm] with x hx ho p q hp hq hsp hsq hmax
    exact hx (by omega) ho p q hp.1 hq.1 hp.2 hq.2 hsp hsq hmax
  have hae := ae_weighted_unique (by omega : 2+2 < n) (by omega) w hw H decode ha hi hm'
    (fun x i j hi hj a ha b hb ham hbm ↦ reverse_unique_location w hw m x i j hi hj
      a b ha hb ham hbm)
  filter_upwards [hae] with x hx ho y S L ⟨p,hp,hm⟩
  refine ⟨p,⟨hp,hm⟩,fun q ⟨hq,hqm⟩ ↦ ?_⟩
  have hp' := (expanded_max w hw x H p).mp ⟨hp,hm⟩
  have hq' := (expanded_max w hw x H q).mp ⟨hq,hqm⟩
  exact hx ho q hq'.1 p hp'.1 hq'.2 hp'.2

private theorem log_gamma_height_neg {a v : ℝ} (ha : 0 < a) (hA : a ≤ 2) (hv : 0 < v) :
    a*log v-v < 0 := by
  have h := log_le_sub_one_of_pos (div_pos hv ha)
  rw [log_div hv.ne' ha.ne'] at h
  have hd := mul_le_mul_of_nonneg_left h ha.le
  have hcancel : a*(v/a) = v := mul_div_cancel₀ _ ha.ne'
  have h₂ : log (2 : ℝ) < 1 := by
    have h' := log_lt_sub_one_of_pos (by norm_num : (0 : ℝ) < 2) (by norm_num)
    linarith
  have hlog := (log_le_log ha hA).trans_lt h₂
  nlinarith only [hd,hcancel,mul_pos ha (sub_pos.mpr hlog)]

private theorem strict_cell_lt_scale_bound {p : EVGEV.Parameters} {x : ℝ}
    (hshape : -1 < p.1) (hupper : p.1 ≤ 1) (hsup : 0 < GEV.supportArg p.1 x p.2) :
    EVGEV.logCell p.1 x p.2 < -log p.2.2 := by
  by_cases h : p.1 = 0
  · let v := exp (-((x-p.2.1)/p.2.2))
    have hv := log_gamma_height_neg (by norm_num : (0 : ℝ) < 1) (by norm_num)
      (show 0 < v from exp_pos _)
    dsimp [v] at hv
    rw [log_exp,one_mul] at hv
    rw [EVGEV.logCell,ite_eq_left h]
    linarith
  · let t := GEV.supportArg p.1 x p.2
    let a := 1+p.1
    let v := t^(-1/p.1)
    have ht : 0 < t := hsup
    have hp : 0 < a := by dsimp [a]; linarith
    have ha : a ≤ 2 := by dsimp [a]; linarith
    have hv : 0 < v := rpow_pos_of_pos ht _
    have hsmall := log_gamma_height_neg hp ha hv
    have hlog : a*log v = (-1/p.1-1)*log t := by
      unfold v
      rw [rpow_def_of_pos ht,log_exp]
      dsimp [a]
      field_simp [h]
      ring
    rw [hlog] at hsmall
    rw [EVGEV.logCell,ite_eq_right h]
    change -log p.2.2 + (-1/p.1-1)*log t-v < -log p.2.2
    linarith only [hsmall]

private theorem held_scale_constant_impl {n : ℕ} (hn : 0 < n) (m s : ℝ) (hs : 0 < s) :
    let x : Fin n → ℝ := fun _ ↦ m
    let S := EVGEV.domain x ∩ {p | p.2.2 = s}
    let L := fun q : EVGEV.Parameters ↦ GEV.logLik x q.1 q.2
    ∀ p, p ∈ S ∧ IsMaxOn L S p ↔ p = (-1,m-s,s) := by
  intro x S L
  let q : EVGEV.Parameters := (-1,m-s,s)
  have hD : q ∈ EVGEV.domain x := reverse_fitted.mpr ⟨hs,fun _ ↦ by dsimp [x]; linarith⟩
  have hq : q ∈ S := ⟨hD,rfl⟩
  have hqval : L q = (n : ℝ) * (-log s) := by
    have h := AE3GEV.reverseLikelihood_eq_gev x (m-s,s)
    change GEV.logLik x (-1) (m-s,s) = _
    rw [← h]
    simp [AE3GEV.reverseLikelihood,x,hs.ne',nsmul_eq_mul]
  have strict (r : EVGEV.Parameters) (hr : r ∈ S) (hne : r ≠ q) : L r < L q := by
    have hscale : r.2.2 = s := hr.2
    have hN : 0 < (n : ℝ) := by exact_mod_cast hn
    have hx : L r = (n : ℝ)*EVGEV.logCell r.1 m r.2 := by
      change (∑ _ : Fin n, EVGEV.logCell r.1 m r.2) = _
      simp [nsmul_eq_mul]
    rw [hx,hqval,mul_lt_mul_iff_of_pos_left hN]
    rcases (show -1 ≤ r.1 from hr.1.1.1).eq_or_lt with h | h
    · have hr' : r = (-1,r.2) := Prod.ext h.symm rfl
      have hrp := reverse_fitted.mp (hr' ▸ hr.1)
      have hloc : m-s ≤ r.2.1 := by
        have hbound := hrp.2 ⟨0,hn⟩
        change m ≤ r.2.1+r.2.2 at hbound
        linarith
      have hneq : m-s ≠ r.2.1 := by
        intro he
        exact hne (Prod.ext h.symm (Prod.ext he.symm hscale))
      have hgt := lt_of_le_of_ne hloc hneq
      have hd : (m-r.2.1)/s < 1 := (div_lt_iff₀ hs).mpr (by linarith)
      rw [← h,EVGEV.logCell]
      norm_num [GEV.supportArg,hscale]
      linarith
    · have ht : 0 < GEV.supportArg r.1 m r.2 := by
        have he := hr.1.2.2 ⟨0,hn⟩
        simpa [x,h.ne'] using he
      simpa only [hscale] using strict_cell_lt_scale_bound h hr.1.1.2 ht
  intro p
  constructor
  · rintro ⟨hp,hm⟩
    by_contra hne
    exact (strict p hp hne).not_ge (hm hq)
  · rintro rfl
    refine ⟨hq,fun r hr ↦ ?_⟩
    rcases eq_or_ne r q with rfl | h
    · exact le_rfl
    · exact (strict r hr h).le

/-- At a held positive scale every nonempty sample attains, and five
ordered levels give an almost-everywhere singleton for the entire fitted branch. -/
theorem held_scale {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} (hs : 0 < s) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      ∃ p ∈ S, IsMaxOn (fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2) S p) ∧
    (∀ m : ℝ,
      let y : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ := fun _ ↦ m
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∀ p, p ∈ S ∧ IsMaxOn L S p ↔ p = (-1,m-s,s)) := by
  let H : Set EVGEV.Parameters := {p | p.2.2=s}
  have hAttain (x : Fin n → ℝ) :
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ H
      ∃ p ∈ S, IsMaxOn (fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2) S p := by
    let y := AE5Lomax.expanded w x
    have hN := AE6Counts.expanded_card_pos hw hn
    obtain ⟨q,hq,hqm⟩ := JoinsGEV.held_scale_attainment hN y hs
    refine ⟨(q.2,q.1,s),⟨hq,rfl⟩,fun r hr ↦ ?_⟩
    have hrs : r.2.2 = s := hr.2
    have hrd := hr.1.2
    have he : r.2 = (r.2.1,s) := Prod.ext rfl hrs
    have hrm := hqm (show (r.2.1,r.1) ∈
      {p : ℝ × ℝ | p.2 ∈ Icc (-1 : ℝ) 1 ∧ (p.1,s) ∈ GEV.domain y p.2} from
        ⟨hr.1.1,he ▸ hrd⟩)
    change GEV.logLik y r.1 (r.2.1,s) ≤ GEV.logLik y q.2 (q.1,s) at hrm
    change GEV.logLik y r.1 r.2 ≤ GEV.logLik y q.2 (q.1,s)
    rwa [he]
  refine ⟨?_,hAttain,fun m ↦ held_scale_constant_impl (AE6Counts.expanded_card_pos hw hn) m s hs⟩
  intro h5
  let decode (a : Fin 2 → ℝ) : EVGEV.Parameters := (1-(a 0)^2,a 1,s)
  have ha (a : Fin 2 → ℝ) : AnalyticAt ℝ decode a :=
    (analyticAt_const.sub ((analytic_coordinate 0 a).pow 2)).prod
      ((analytic_coordinate 1 a).prod analyticAt_const)
  have hi : range decode = {p | p.1 ≤ 1 ∧ p ∈ H} := by
    ext p
    constructor
    · rintro ⟨a,rfl⟩
      exact ⟨sub_le_self _ (sq_nonneg _),rfl⟩
    · intro h
      have hh : 0 ≤ 1-p.1 := sub_nonneg.mpr h.1
      exact ⟨![sqrt (1-p.1),p.2.1],Prod.ext (by simp [decode,sq_sqrt hh]) (Prod.ext rfl h.2.symm)⟩
  have hmix := held_scale_no_mixed_height_tie w hw s
  have hmix' : ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters, p ∈ EVGEV.domain x ∩ H → q ∈ EVGEV.domain x ∩ H →
      -1 < p.1 → q.1 = -1 → IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ H) p →
      weightedLog w p x ≠ weightedLog w q x := by
    filter_upwards [hmix] with x hx ho p q hp hq hsp hsq hmax
    exact hx (by omega) ho p q hp.1 hq.1 hp.2 hq.2 hsp hsq hmax
  have hae := ae_weighted_unique (by omega : 2+2 < n) (by omega) w hw H decode ha hi hmix'
    (fun x i _ hi _ a ha b hb ham hbm ↦ reverse_unique_scale w hw hs x i hi a b ha hb ham hbm)
  filter_upwards [hae] with x hx ho y S L
  obtain ⟨p,hp,hm⟩ := hAttain x
  refine ⟨p,⟨hp,hm⟩,fun q ⟨hq,hqm⟩ ↦ ?_⟩
  have hp' := (expanded_max w hw x H p).mp ⟨hp,hm⟩
  have hq' := (expanded_max w hw x H q).mp ⟨hq,hqm⟩
  exact hx ho q hq'.1 p hp'.1 hq'.2 hp'.2


end

end UnivariateML.AE10GEV

end
