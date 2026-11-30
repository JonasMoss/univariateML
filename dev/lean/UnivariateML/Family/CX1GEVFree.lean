module

public import UnivariateML.Family.AE10GEV
public import UnivariateML.Generic.CX1Intervals
public import Mathlib.Analysis.MeanInequalitiesPow
import Mathlib.Tactic

/-!
# Exact lower comparison and reverse-side strip for the all-free GEV path

## Deviations

These results prove the lower-end strict comparison, uniform loss through
shape minus 99/100, uniqueness of the nuisance fit at each fitted shape, and
boundedness of the competitive parameter region. To locate the specified least
equality and count exactly two winners, the remaining comparisons concern
the upper data endpoint, exterior shapes, and positive-profile curvature.
-/

@[expose] public section

namespace UnivariateML.CX1GEVFree

open Set Real
open Inclusion Inclusion.IntervalDyadicReal

noncomputable section

private def x (t : ℝ) : Fin 4 → ℝ := ![0,t,1,2-t]
private def a₀ : ℝ := 29494/100000
private def b₀ : ℝ := 29497/100000
private def faceScale (t : ℝ) : ℝ := 5/4-t
private def face (t : ℝ) : ℝ := -4-4*log (faceScale t)

private theorem sample_nonneg {t : ℝ} (ht : t ∈ Icc a₀ b₀) (i : Fin 4) : 0 ≤ x t i := by
  have h₁ := ht.1
  have h₂ := ht.2
  norm_num [a₀,b₀] at h₁ h₂
  fin_cases i <;> norm_num [x] <;> linarith

private theorem face_scale_bounds {t : ℝ} (ht : t ∈ Icc a₀ b₀) :
    (1/2 : ℝ) ≤ faceScale t ∧ faceScale t ≤ 2 := by
  have h₁ := ht.1
  have h₂ := ht.2
  norm_num [a₀,b₀] at h₁ h₂
  unfold faceScale
  constructor <;> linarith

private theorem reverse_winner {t : ℝ} (ht : t ∈ Icc a₀ b₀) :
    GEV.IsMLE (x t) (-1) (3/4,faceScale t) ∧
    GEV.logLik (x t) (-1) (3/4,faceScale t) = face t := by
  have hM (i : Fin 4) : x t i ≤ 2-t := by
    have h := ht.2
    norm_num [b₀] at h
    fin_cases i <;> norm_num [x] <;> linarith
  have hne : LocationScale.Nonconstant (x t) := ⟨0,2,by norm_num [x]⟩
  have hs : (∑ i, x t i) = 3 := by
    norm_num [x, Fin.sum_univ_four]
    ring
  have h₁ := (GEV.reverse_exponential_unique hne hM ⟨3,by simp [x]⟩).1
  rw [hs] at h₁
  have hS : 0 < faceScale t := (by norm_num : (0 : ℝ) < 1/2).trans_le
    (face_scale_bounds ht).1
  have he : 2-t-3/4 = faceScale t := by unfold faceScale; ring
  change GEV.IsMLE (x t) (-1) (3/4,2-t-3/4) at h₁
  rw [he] at h₁
  refine ⟨h₁,?_⟩
  norm_num [face, GEV.logLik, GEV.supportArg, x, Fin.sum_univ_four]
  field_simp
  ring

private def w (t ξ v : ℝ) (i : Fin 4) : ℝ :=
  exp ((-1/ξ)*log (1+ξ*x t i/v))

private def meanW (t ξ v : ℝ) : ℝ := (∑ i, w t ξ v i)/4

private theorem pivot_witness {t ξ v : ℝ} (ht : t ∈ Icc a₀ b₀)
    (hξ : 0 < ξ) (hv : 0 < v) :
    let W := meanW t ξ v
    let s := v*exp (-ξ*log W)
    let m := (s-v)/ξ
    (m,s) ∈ GEV.domain (x t) ξ ∧
      GEV.logLik (x t) ξ (m,s) =
        -4-4*log v-4*log W+(-1/ξ-1)*∑ i, log (1+ξ*x t i/v) := by
  intro W s m
  let A := fun i : Fin 4 ↦ 1+ξ*x t i/v
  have hA i : 0 < A i := by
    dsimp [A]
    positivity [sample_nonneg ht i]
  have hW : 0 < W := div_pos (Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty)
    (by norm_num)
  have hs : 0 < s := mul_pos hv (exp_pos _)
  have hArg i : GEV.supportArg ξ (x t i) (m,s) = (v/s)*A i := by
    unfold GEV.supportArg
    dsimp [m,A]
    field_simp
    ring
  have hArgP i : 0 < GEV.supportArg ξ (x t i) (m,s) := by
    rw [hArg]
    exact mul_pos (div_pos hv hs) (hA i)
  refine ⟨⟨hs,fun i ↦ by simpa only [if_neg (show ξ ≠ -1 by linarith)] using hArgP i⟩,?_⟩
  have hlogS : log s = log v-ξ*log W := by
    dsimp [s]
    rw [log_mul hv.ne' (exp_pos _).ne', log_exp]
    ring
  have hLog i : log (GEV.supportArg ξ (x t i) (m,s)) = ξ*log W + log (A i) := by
    rw [hArg, log_mul (div_pos hv hs).ne' (hA i).ne', log_div hv.ne' hs.ne', hlogS]
    ring
  have hRate i : GEV.supportArg ξ (x t i) (m,s)^(-1/ξ) = w t ξ v i/W := by
    rw [rpow_def_of_pos (hArgP i), hLog]
    have he : (ξ*log W+log (A i))*(-1/ξ) = -log W+(-1/ξ)*log (A i) := by
      field_simp
      ring
    rw [he, exp_add, exp_neg, exp_log hW]
    unfold w A
    ring
  have hSum : (∑ i, w t ξ v i/W) = 4 := by
    rw [← Finset.sum_div]
    change (∑ i, w t ξ v i)/((∑ i, w t ξ v i)/4) = 4
    have hZ : (∑ i, w t ξ v i) ≠ 0 :=
      (Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty).ne'
    field_simp
  have hcell i :
      EVGEV.logCell ξ (x t i) (m,s) =
        (-log s + (-1/ξ-1)*(ξ*log W)) + (-1/ξ-1)*log (A i) - w t ξ v i/W := by
    simp only [EVGEV.logCell, if_neg hξ.ne', Prod.snd, hLog, hRate]
    ring
  change (∑ i, EVGEV.logCell ξ (x t i) (m,s)) = _
  simp only [hcell, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Nat.cast_ofNat, hSum]
  rw [hlogS]
  dsimp only [A]
  field_simp
  ring

private def point (q : ℚ) : Interval Dyadic := rat q 45

private theorem point_mem (q : ℚ) : (q : ℝ) ∈ point q := ratCast_mem q 45

private def logBox (I : Interval Dyadic) : Interval Dyadic := CX1Intervals.log I 45

private def expBox (I : Interval Dyadic) : Interval Dyadic :=
  IntervalDyadicReal.exp I 45

private def productSum (A B C : Interval Dyadic) : Interval Dyadic := (A.add B).add C

private def logA₁ : Interval Dyadic := logBox (point (1+(7/6)*(29494/100000)))
private def logA₂ : Interval Dyadic := logBox (point (13/6))
private def logA₃ : Interval Dyadic := logBox (point (1+(7/6)*(2-29494/100000)))

private def weightBox (A : Interval Dyadic) : Interval Dyadic :=
  expBox ((point (-400/147)).mul A)

private def meanBox : Interval Dyadic :=
  (point (1/4)).mul ((point 1).add (productSum
    (weightBox logA₁) (weightBox logA₂) (weightBox logA₃)))

private def gapBox : Interval Dyadic :=
  (((point 4).mul (logBox (point (5/4-29494/100000)))).sub
    ((point 4).mul (logBox (point (63/200))))).sub
    (((point 4).mul (logBox meanBox)).add
      ((point (400/147+1)).mul (productSum logA₁ logA₂ logA₃)))

set_option maxRecDepth 10000 in
set_option maxHeartbeats 0 in
private theorem lower_checked : (Interval.lt (point 0) gapBox).isTrue = true := by
  decide +kernel

private theorem lower_gap :
    -4-4*log (63/200)-4*log (meanW a₀ (147/400) (63/200)) +
        (-1/(147/400)-1)*∑ i : Fin 4, log (1+(147/400)*x a₀ i/(63/200)) >
      face a₀ := by
  have hA : log (1+(7/6)*(29494/100000 : ℝ)) ∈ logA₁ := by
    apply CX1Intervals.log_mem _ (by norm_num)
    simpa using point_mem (1+(7/6)*(29494/100000))
  have hB : log (13/6 : ℝ) ∈ logA₂ := by
    apply CX1Intervals.log_mem _ (by norm_num)
    simpa using point_mem (13/6)
  have hC : log (1+(7/6)*(2-29494/100000 : ℝ)) ∈ logA₃ := by
    apply CX1Intervals.log_mem _ (by norm_num)
    simpa using point_mem (1+(7/6)*(2-29494/100000))
  have hwt {z : ℝ} {I : Interval Dyadic} (hz : z ∈ I) :
      Real.exp ((-400/147)*z) ∈ weightBox I :=
    exp_mem (mul_mem (by simpa using point_mem (-400/147)) hz) 45
  have hW : meanW a₀ (147/400) (63/200) ∈ meanBox := by
    have h := mul_mem (show (1/4 : ℝ) ∈ point (1/4) by simpa using point_mem (1/4))
      (add_mem (show (1 : ℝ) ∈ point 1 by simpa using point_mem 1)
        (add_mem (add_mem (hwt hA) (hwt hB)) (hwt hC)))
    convert h using 1 <;>
      first | rfl | (unfold meanW w x a₀; norm_num [Fin.sum_univ_four]; ring)
  have hW' : 0 < meanW a₀ (147/400) (63/200) :=
    div_pos (Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty) (by norm_num)
  have hf : log (faceScale a₀) ∈ logBox (point (5/4-29494/100000)) := by
    apply CX1Intervals.log_mem _ (by norm_num [faceScale,a₀])
    simpa [faceScale,a₀] using point_mem (5/4-29494/100000)
  have hv : log (63/200 : ℝ) ∈ logBox (point (63/200)) := by
    apply CX1Intervals.log_mem _ (by norm_num)
    simpa using point_mem (63/200)
  have h4 : (4 : ℝ) ∈ point 4 := by simpa using point_mem 4
  have h₀ : (0 : ℝ) ∈ point 0 := by simpa using point_mem 0
  have hc : (400/147+1 : ℝ) ∈ point (400/147+1) := by
    simpa using point_mem (400/147+1)
  have h := lt_mem h₀ (sub_mem (sub_mem (mul_mem h4 hf) (mul_mem h4 hv))
    (add_mem (mul_mem h4 (CX1Intervals.log_mem hW hW' 45))
      (mul_mem hc (add_mem (add_mem hA hB) hC))))
  have he : Interval.lt (point 0) gapBox = IntervalBool.true := by
    exact IntervalBool.eq_true_of_isTrue_eq_true lower_checked
  change (_ : Prop) ∈ Interval.lt (point 0) gapBox at h
  rw [he] at h
  have hg := IntervalBool.mem_true_iff.mp h
  unfold face
  norm_num [x,a₀,Fin.sum_univ_four] at hg ⊢
  linarith

/-- At the left endpoint of the written all-free bracket, a strictly
supported positive-shape point beats the entire reverse-exponential branch. -/
theorem all_free_lower_endpoint :
    let t := (29494/100000 : ℝ)
    let y : Fin 4 → ℝ := ![0,t,1,2-t]
    ∃ p ∈ EVGEV.domain y, p.1 ∈ Ioo (8/25 : ℝ) (21/50) ∧
      ∀ q ∈ EVGEV.domain y, q.1 = -1 →
        GEV.logLik y q.1 q.2 < GEV.logLik y p.1 p.2 := by
  dsimp only
  have ht : a₀ ∈ Icc a₀ b₀ := ⟨le_rfl,by norm_num [a₀,b₀]⟩
  obtain ⟨hd,hL⟩ := pivot_witness ht (ξ := 147/400) (v := 63/200) (by norm_num) (by norm_num)
  obtain ⟨hface,hval⟩ := reverse_winner ht
  let s := (63/200 : ℝ)*Real.exp (-(147/400)*log (meanW a₀ (147/400) (63/200)))
  let m := (s-63/200)/(147/400)
  refine ⟨(147/400,m,s),⟨by norm_num,hd⟩,by norm_num,?_⟩
  rintro ⟨ξ,q⟩ hq h
  change ξ = -1 at h
  subst ξ
  have hF := hface.2 hq.2
  rw [hval] at hF
  change GEV.logLik (x a₀) (-1) q < GEV.logLik (x a₀) (147/400) (m,s)
  have hl : GEV.logLik (x a₀) (147/400) (m,s) = _ := hL
  rw [hl]
  exact hF.trans_lt lower_gap

private theorem normalized_sum (t E : ℝ) (hd : 0 < E-3/4) :
    (∑ i, (E-x t i)/(E-3/4)) = 4 := by
  rw [← Finset.sum_div, div_eq_iff hd.ne']
  norm_num [x,Fin.sum_univ_four]
  ring

private theorem normalized_reverse_bound {t E a s : ℝ}
    (ha : 1 < a) (hs : 0 < s) (hD : 0 < E-3/4)
    (hG : ∀ i, 0 < E-x t i) :
    let d := E-3/4
    let q := fun i ↦ (E-x t i)/d
    GEV.logLik (x t) (-1/a) (E-a*s,s) ≤
      -4-4*log d+4*log a+(a-1)*∑ i, log (q i) := by
  intro d q
  let u := a*s/d
  have hap : 0 < a := zero_lt_one.trans ha
  have hu : 0 < u := div_pos (mul_pos hap hs) hD
  have hq i : 0 < q i := div_pos (hG i) hD
  have hsum : (∑ i, q i) = 4 := normalized_sum t E hD
  have hpow : 4 ≤ ∑ i, (q i)^a := by
    have h := rpow_arith_mean_le_arith_mean_rpow Finset.univ (fun _ : Fin 4 ↦ (1/4 : ℝ)) q
      (fun _ _ ↦ by norm_num) (by norm_num [Finset.sum_const, nsmul_eq_mul])
      (fun i _ ↦ (hq i).le) ha.le
    simp only [← Finset.mul_sum, hsum] at h
    norm_num at h
    linarith
  have hξ : (-1 : ℝ)/a ≠ 0 := div_ne_zero (by norm_num) hap.ne'
  have ha' : (-1 : ℝ)/(-1/a) = a := by field_simp
  have harg i : GEV.supportArg (-1/a) (x t i) (E-a*s,s) = q i/u := by
    unfold GEV.supportArg q u
    dsimp only
    field_simp [show d ≠ 0 from hD.ne',hap.ne',hs.ne']
    ring
  have hscale : log s = log u+log d-log a := by
    dsimp [u]
    rw [log_div (mul_pos hap hs).ne' hD.ne', log_mul hap.ne' hs.ne']
    ring
  have hcell i : EVGEV.logCell (-1/a) (x t i) (E-a*s,s) =
      log a-log d-a*log u+(a-1)*log (q i)-(q i)^a/u^a := by
    simp only [EVGEV.logCell,if_neg hξ,ha',harg,log_div (hq i).ne' hu.ne',
      div_rpow (hq i).le hu.le,Prod.snd,hscale]
    ring
  change (∑ i, EVGEV.logCell (-1/a) (x t i) (E-a*s,s)) ≤ _
  simp only [hcell, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum,
    ← Finset.sum_div, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    Nat.cast_ofNat]
  have hUp := rpow_pos_of_pos hu a
  have hlog := log_le_sub_one_of_pos (div_pos one_pos hUp)
  rw [log_div one_ne_zero hUp.ne',log_one,log_rpow hu,zero_sub] at hlog
  have hsumP := div_le_div_of_nonneg_right hpow hUp.le
  linarith [show (4 : ℝ)/u^a = 4*(1/u^a) by ring,
    show (4 : ℝ)*(a*log u) = a*log u*4 by ring]

private theorem losing_strip {t : ℝ} (ht : t ∈ Icc a₀ b₀)
    {p : EVGEV.Parameters} (hp : p ∈ EVGEV.domain (x t))
    (hlo : -1 < p.1) (hhi : p.1 ≤ -99/100) :
    GEV.logLik (x t) p.1 p.2 < face t := by
  have hneg : p.1 < 0 := by linarith
  let a := -1/p.1
  have ha : 1 < a := (lt_div_iff_of_neg hneg).2 (by linarith)
  have ha' : a ≤ 100/99 := (div_le_iff_of_neg hneg).2 (by linarith)
  have hξ : (-1 : ℝ)/a = p.1 := by simp [a, div_div_eq_mul_div]
  have haξ : a*p.1 = -1 := by unfold a; field_simp [hneg.ne]
  let s := p.2.2
  have hs : 0 < s := hp.2.1
  let E := p.2.1+a*s
  have hgap (i : Fin 4) : 0 < E-x t i := by
    have h := hp.2.2 i
    rw [if_neg hlo.ne'] at h
    have hs' : 0 < a*s := mul_pos (zero_lt_one.trans ha) hs
    have h₁ := mul_pos hs' h
    have he : (a*s)*GEV.supportArg p.1 (x t i) p.2 = E-x t i := by
      change (a*s)*(1+p.1*((x t i-p.2.1)/s)) = p.2.1+a*s-x t i
      field_simp [hs.ne']
      linear_combination (x t i - p.2.1) * haξ
    rwa [he] at h₁
  let δ := E-(2-t)
  have hδ : 0 < δ := by simpa [δ,x] using hgap 3
  let d := E-3/4
  let q := fun i : Fin 4 ↦ (E-x t i)/d
  have hD : d = faceScale t+δ := by unfold d δ faceScale; ring
  have hF : 0 < faceScale t := (by norm_num : (0 : ℝ) < 1/2).trans_le (face_scale_bounds ht).1
  have hd : 0 < d := by linarith
  have hq i : 0 < q i := div_pos (hgap i) hd
  have hqsum : ∑ i, q i = 4 := normalized_sum t E hd
  let v := q 3
  let u := a-1
  have hv : 0 < v := hq 3
  have hu : 0 < u := sub_pos.mpr ha
  have hcorner : log (4/3 : ℝ) ≤ 1/3 := by
    have h := log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 4/3)
    linarith
  have hQ i : log (q i) ≤ 1/3+(3/4)*q i-1 := by
    have h := log_le_sub_one_of_pos (div_pos (hq i) (by norm_num : (0 : ℝ) < 4/3))
    rw [log_div (hq i).ne' (by norm_num)] at h
    linarith
  have hlogsum : ∑ i, log (q i) ≤ log v+1 := by
    rw [Fin.sum_univ_four] at hqsum ⊢
    change _ ≤ log (q 3)+1
    linarith [hQ 0,hQ 1,hQ 2,hv]
  have hgaplog : log (faceScale t)-log d ≤ -v := by
    have h := log_le_sub_one_of_pos (div_pos hF hd)
    rw [log_div hF.ne' hd.ne'] at h
    have he : faceScale t/d-1 = -v := by
      change faceScale t/d-1 = -((E-x t 3)/d)
      rw [show x t 3 = 2-t by simp [x]]
      field_simp [hd.ne']
      unfold d faceScale
      ring
    rwa [he] at h
  have hlog2 : (2 : ℝ)/3 ≤ log 2 := by
    have h := le_log_one_add_of_nonneg (show (0 : ℝ) ≤ 1 by norm_num)
    norm_num at h ⊢
    exact h
  have hlogU : log (u/4) < -4 := by
    have hlt : u/4 < (1/64 : ℝ) := by dsimp [u]; linarith
    have h := log_lt_log (by positivity : 0 < u/4) hlt
    rw [log_div one_ne_zero (by norm_num), log_one,
      show (64 : ℝ) = 2^6 by norm_num, log_pow] at h
    linarith
  have hV := log_le_sub_one_of_pos (div_pos hv (by positivity : 0 < u/4))
  rw [log_div hv.ne' (by positivity)] at hV
  have hupper := mul_le_mul_of_nonneg_left hV hu.le
  have hscale : u*(v/(u/4)-1) = 4*v-u := by field_simp <;> ring
  rw [hscale] at hupper
  have hB := normalized_reverse_bound ha hs hd hgap
  change GEV.logLik (x t) (-1/a) (E-a*s,s) ≤
    -4-4*log d+4*log a+(a-1)*∑ i, log (q i) at hB
  rw [hξ,show E-a*s = p.2.1 by unfold E; ring] at hB
  change GEV.logLik (x t) p.1 p.2 ≤ _ at hB
  have hla := log_le_sub_one_of_pos (zero_lt_one.trans ha)
  have hY := mul_le_mul_of_nonneg_left hlogsum hu.le
  have hlt := mul_lt_mul_of_pos_left hlogU hu
  change log a ≤ u at hla
  change GEV.logLik (x t) p.1 p.2 ≤ -4-4*log d+4*log a+u*∑ i, log (q i) at hB
  unfold face
  nlinarith only [hB,hgaplog,hla,hY,hlt,hupper]

/-- Shapes from the right of minus one through minus 99/100 lose to the
reverse exponential on the whole data bracket, uniformly in location and scale. -/
theorem all_free_losing_strip :
    ∀ t ∈ Icc (29494/100000 : ℝ) (29497/100000),
      let y : Fin 4 → ℝ := ![0,t,1,2-t]
      ∀ p ∈ EVGEV.domain y, -1 < p.1 → p.1 ≤ -99/100 →
        GEV.logLik y p.1 p.2 < -4-4*log (5/4-t) :=
  fun _ ht _ hp hlo hhi ↦ losing_strip ht hp hlo hhi

/-- Each shape in the fitted interval has a unique optimizing location and
scale on the full four-level data bracket. -/
theorem all_free_fixed_shape_unique {t ξ : ℝ}
    (ht : t ∈ Icc (29494/100000 : ℝ) (29497/100000))
    (hξ : ξ ∈ Icc (-1 : ℝ) 1) :
    ∃! p, GEV.IsMLE (![0,t,1,2-t] : Fin 4 → ℝ) ξ p := by
  change ∃! p, GEV.IsMLE (x t) ξ p
  have hx : LocationScale.Nonconstant (x t) := ⟨0,2,by norm_num [x]⟩
  have h₁ : 0 < t := (by norm_num : (0 : ℝ) < 29494/100000).trans_le ht.1
  have h₂ : t < 2 := ht.2.trans_lt (by norm_num)
  have hc : Frechet.minimumCount (GEV.lowerGaps (x t) 0) = 1 := by
    have hf : (Finset.univ.filter (fun i ↦ GEV.lowerGaps (x t) 0 i = 0)) =
        ({0} : Finset (Fin 4)) := by
      ext i
      fin_cases i <;> simp [GEV.lowerGaps,x,h₁.ne',sub_ne_zero.mpr h₂.ne']
    simp [Frechet.minimumCount,hf]
  obtain ⟨p,hp⟩ :=
    (GEV.fixed_shape_exists_iff (xi := ξ) hx (sample_nonneg ht) ⟨0,rfl⟩).2
      ⟨hξ.1,fun _ ↦ by rw [hc]; norm_num; linarith [hξ.2]⟩
  exact ⟨p,hp,fun _ hq ↦ GEV.fixed_shape_unique hx hq hp⟩

private theorem separated {t : ℝ} (ht : t ∈ Icc a₀ b₀) {i j : Fin 4} (hne : i ≠ j) :
    (1/5 : ℝ) ≤ |x t i-x t j| := by
  have hl := ht.1
  have hu := ht.2
  norm_num [a₀,b₀] at hl hu
  fin_cases i <;> fin_cases j <;> norm_num at hne <;> norm_num [x] <;> rw [le_abs] <;>
    first | (left; linarith) | (right; linarith)

private theorem confine {t : ℝ} (ht : t ∈ Icc a₀ b₀) {p : EVGEV.Parameters}
    (hp : p ∈ EVGEV.domain (x t)) (hv : face t ≤ GEV.logLik (x t) p.1 p.2) :
    p.2.1 ∈ Icc (-exp 100) (exp 100) ∧ p.2.2 ∈ Icc (exp (-20)) (exp 5) := by
  let m := p.2.1
  let s := p.2.2
  let f (i : Fin 4) := EVGEV.logCell p.1 (x t i) p.2
  have hs : 0 < s := hp.2.1
  have hlog₂ := log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)
  have hSpos : 0 < faceScale t := (by norm_num : (0 : ℝ) < 1/2).trans_le (face_scale_bounds ht).1
  have hF : -8 ≤ face t := by
    have hl := log_le_log hSpos (face_scale_bounds ht).2
    unfold face
    linarith
  have hV : -8 ≤ ∑ i, f i := hF.trans hv
  have hcell i := (EVGEV.fitted_logDensity_envelopes hp.1 hs (hp.2.2 i)).1
  have hnear (i : Fin 4) : f i ≤ -log s+2 := by linarith [hcell i]
  have hfar (i : Fin 4) (hi : 1/10 ≤ |x t i-m|) : f i ≤ log s+7 := by
    have hne : x t i ≠ m := by rintro he; rw [he,sub_self,abs_zero] at hi; norm_num at hi
    have hlog : -3 ≤ log ((1 : ℝ)/10) := by
      rw [log_div one_ne_zero (by norm_num),log_one]
      have hh : log (10 : ℝ) < 3 := (log_lt_iff_lt_exp (by norm_num)).2
        (lt_of_lt_of_le (by norm_num [Finset.sum_range_succ,Nat.factorial])
          (sum_le_exp_of_nonneg (by norm_num : (0 : ℝ) ≤ 3) 4))
      linarith
    have hh := log_le_log (by norm_num : (0 : ℝ) < 1/10) hi
    have h := (EVGEV.fitted_logDensity_envelopes hp.1 hs (hp.2.2 i)).2.1 hne
    change f i ≤ log s+2*log 2-1-2*log |x t i-m| at h
    linarith
  have hU : s ≤ exp 5 := by
    by_contra! h
    have hh := log_lt_log (exp_pos _) h
    rw [log_exp] at hh
    rw [Fin.sum_univ_four] at hV
    linarith [hnear 0,hnear 1,hnear 2,hnear 3]
  have hL : exp (-20) ≤ s := by
    by_contra! h
    have hS := log_lt_log hs h
    rw [log_exp] at hS
    have apart (i j : Fin 4) (hne : i ≠ j) (hi : |x t i-m| < 1/10) :
        1/10 ≤ |x t j-m| := by
      by_contra! hj
      have hh := abs_sub_le (x t i) m (x t j)
      rw [abs_sub_comm m] at hh
      linarith [separated ht hne]
    rw [Fin.sum_univ_four] at hV
    by_cases h0 : |x t 0-m| < 1/10
    · linarith [hnear 0,hfar 1 (apart 0 1 (by decide) h0),hfar 2 (apart 0 2 (by decide) h0),
        hfar 3 (apart 0 3 (by decide) h0)]
    by_cases h1 : |x t 1-m| < 1/10
    · linarith [hnear 1,hfar 0 (apart 1 0 (by decide) h1),hfar 2 (apart 1 2 (by decide) h1),
        hfar 3 (apart 1 3 (by decide) h1)]
    by_cases h2 : |x t 2-m| < 1/10
    · linarith [hnear 2,hfar 0 (apart 2 0 (by decide) h2),hfar 1 (apart 2 1 (by decide) h2),
        hfar 3 (apart 2 3 (by decide) h2)]
    · linarith [hnear 3,hfar 0 (le_of_not_gt h0),hfar 1 (le_of_not_gt h1),hfar 2 (le_of_not_gt h2)]
  refine ⟨?_,⟨hL,hU⟩⟩
  by_contra H
  have hm : exp 100 < |m| := by
    rw [Set.mem_Icc,not_and_or] at H
    rcases H with hl | hu
    · exact (lt_neg.mp (lt_of_not_ge hl)).trans_le (neg_le_abs _)
    · exact (lt_of_not_ge hu).trans_le (le_abs_self _)
  have hn : x t 0 ≠ m := by
    simp only [x,Matrix.cons_val_zero] 
    intro h
    rw [← h,abs_zero] at hm
    exact (exp_pos _).not_gt hm
  have h := (EVGEV.fitted_logDensity_envelopes hp.1 hs (hp.2.2 0)).2.1 hn
  change f 0 ≤ log s+2*log 2-1-2*log |x t 0-m| at h
  simp only [x,Matrix.cons_val_zero,zero_sub,abs_neg] at h
  have hlo := log_le_log (exp_pos _) hL
  have hma := log_lt_log (exp_pos _) hm
  rw [log_exp] at hlo hma
  rw [Fin.sum_univ_four] at hV
  linarith [hnear 1,hnear 2,hnear 3]

/-- Every fit that reaches the reverse-exponential value on the written
all-free crossing bracket lies in one fixed location and scale box. -/
theorem all_free_competitive_bounded {t : ℝ}
    (ht : t ∈ Icc (29494/100000 : ℝ) (29497/100000))
    {p : EVGEV.Parameters} (hp : p ∈ EVGEV.domain (![0,t,1,2-t] : Fin 4 → ℝ))
    (h : -4-4*log (5/4-t) ≤ GEV.logLik (![0,t,1,2-t] : Fin 4 → ℝ) p.1 p.2) :
    p.2.1 ∈ Icc (-exp 100) (exp 100) ∧ p.2.2 ∈ Icc (exp (-20)) (exp 5) :=
  confine ht hp h

end

end UnivariateML.CX1GEVFree

end
