module

public import UnivariateML.Family.RBHuber

import Mathlib.Analysis.Complex.HasPrimitives
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Analytic.IsolatedZeros
import Mathlib.Tactic.Convert
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Real Filter
open scoped Topology

namespace UnivariateML.MC1Huber

open LocScaleHuber

noncomputable section

private def kernel (t : ℝ) := exp (-(t^2/2))

private def coreIntegral (c : ℝ) := ∫ t in (0 : ℝ)..c, kernel t

private theorem kernel_analytic (c : ℝ) : AnalyticAt ℝ kernel c := by
  unfold kernel
  fun_prop

private theorem coreIntegral_analytic (c : ℝ) : AnalyticAt ℝ coreIntegral c := by
  let k (z : ℂ) := Complex.exp (-(z^2/2))
  have hk : Differentiable ℂ k := by unfold k; fun_prop
  obtain ⟨G,hG⟩ := hk.isExactOn_univ
  have hdiff : Differentiable ℂ G := fun z ↦ (hG z (mem_univ _)).differentiableAt
  let g (t : ℝ) := (G (t : ℂ)).re
  have hg (t : ℝ) : HasDerivAt g (kernel t) t := by
    have hk' : k (t : ℂ) = (kernel t : ℂ) := by
      simp [k,kernel]
    simpa only [hk',Complex.ofReal_re] using (hG (t : ℂ) (mem_univ _)).real_of_complex
  have hI : coreIntegral = fun t ↦ g t - g 0 := by
    funext t
    exact intervalIntegral.integral_eq_sub_of_hasDerivAt
      (fun x _ ↦ hg x) ((continuous_iff_continuousAt.mpr fun u ↦ (kernel_analytic u).continuousAt).intervalIntegrable _ _)
  rw [hI]
  exact (hdiff.analyticAt (c : ℂ)).re_ofReal.sub analyticAt_const

private def analyticShare (c : ℝ) := kernel c / (kernel c + c * coreIntegral c)

private theorem denom_pos (c : ℝ) : 0 < kernel c + c * coreIntegral c := by
  have hk : ∀ t, 0 ≤ kernel t := fun _ ↦ (exp_pos _).le
  have hp : 0 < kernel c := exp_pos _
  rcases le_or_gt 0 c with hc | hc
  · have hi : 0 ≤ coreIntegral c := intervalIntegral.integral_nonneg_of_forall hc hk
    exact add_pos_of_pos_of_nonneg hp (mul_nonneg hc hi)
  · have hi : coreIntegral c ≤ 0 := by
      unfold coreIntegral
      rw [intervalIntegral.integral_symm]
      exact neg_nonpos.mpr (intervalIntegral.integral_nonneg_of_forall hc.le hk)
    exact add_pos_of_pos_of_nonneg hp (mul_nonneg_of_nonpos_of_nonpos hc.le hi)

private theorem share_analytic (c : ℝ) : AnalyticAt ℝ analyticShare c :=
  (kernel_analytic c).div
    ((kernel_analytic c).add (analyticAt_id.mul (coreIntegral_analytic c))) (denom_pos c).ne'

private theorem share_pos (c : ℝ) : 0 < analyticShare c :=
  div_pos (exp_pos _) (denom_pos c)

private theorem share_eq {c : ℝ} (hc : 0 < c) : tailShare c = analyticShare c := by
  have h : c * normalizer c = 2 * (kernel c + c * coreIntegral c) := by
    change c * (2 * coreIntegral c + 2 * kernel c / c) = _
    field_simp; ring
  change 2 * kernel c / (c * normalizer c) = _
  unfold analyticShare
  rw [h, mul_div_mul_left _ _ (by norm_num : (2 : ℝ) ≠ 0)]

private theorem finite_analytic_roots (f : ℝ → ℝ) (hf : ∀ x, AnalyticAt ℝ f x)
    {T : ℝ} (hT : ∀ x, T ≤ x → f x ≠ 0) :
    {c ∈ Ioi (0 : ℝ) | f c = 0}.Finite := by
  by_contra hfinite
  have hsub : {c ∈ Ioi (0 : ℝ) | f c = 0} ⊆ Icc 0 T :=
    fun c hc ↦ ⟨hc.1.le, le_of_lt (lt_of_not_ge fun h ↦ hT c h hc.2)⟩
  obtain ⟨c,_,hc⟩ := (show {c ∈ Ioi (0 : ℝ) | f c = 0}.Infinite from hfinite)
    |>.exists_accPt_of_subset_isCompact isCompact_Icc hsub
  have hfreq : ∃ᶠ x in 𝓝[≠] c, f x = (fun _ : ℝ ↦ (0 : ℝ)) x :=
    (accPt_iff_frequently_nhdsNE.mp hc).mono fun _ h ↦ h.2
  have he := AnalyticOnNhd.eq_of_frequently_eq (fun x _ ↦ hf x)
    (fun _ _ ↦ analyticAt_const) hfreq
  exact hT T le_rfl (congrFun he T)

private theorem core_roots_finite {N Q A B : ℝ} (hQ : 0 ≤ Q) (hA : A ≠ 0)
    (hB : 0 < B) (hN : 0 < N) :
    {c ∈ Ioi (0 : ℝ) | Q*(c^2*B+N*analyticShare c)^2 +
      A^2*c^2*(c^2*B+N*analyticShare c-N) = 0}.Finite := by
  refine finite_analytic_roots _ ?_ (T := 1 + N/B) ?_
  · intro c
    have hq := share_analytic c
    fun_prop
  · intro c hc
    -- Any cutoff at least 1 + N/B makes the second summand positive.
    have hb : 0 < N / B := div_pos hN hB
    have hc' : 1 + N/B ≤ c := hc
    have hc1 : 1 ≤ c := by linarith
    have hcb : N < c*B := (div_lt_iff₀ hB).mp (by linarith)
    have hcs : N < c^2*B := hcb.trans_le
      (mul_le_mul_of_nonneg_right (by nlinarith) hB.le)
    have hsum : 0 < c^2*B + N*analyticShare c-N := by
      linarith [mul_pos hN (share_pos c)]
    exact ne_of_gt (add_pos_of_nonneg_of_pos (mul_nonneg hQ (sq_nonneg _))
      (mul_pos (mul_pos (sq_pos_of_ne_zero hA) (sq_pos_of_pos (by linarith))) hsum))

private theorem tail_roots_finite :
    {c ∈ Ioi (0 : ℝ) | analyticShare c + c^2 - 1 = 0}.Finite := by
  refine finite_analytic_roots _ ?_ (T := 1) ?_
  · intro c
    have hq := share_analytic c
    fun_prop
  · intro c hc
    exact ne_of_gt (by nlinarith [share_pos c])

private theorem max_sq_deriv (a : ℝ) :
    HasDerivAt (fun t ↦ (max t 0)^2/2) (max a 0) a := by
  have hd (t : ℝ) : HasDerivAt (fun q : ℝ ↦ q^2/2) t t := by
    convert ((hasDerivAt_id t).pow 2).div_const 2 using 1
    · rfl
    · change t = 2*t^1*1/2
      ring
  rcases lt_trichotomy a 0 with ha | rfl | ha
  · rw [max_eq_right ha.le]
    apply (hasDerivAt_const a (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds ha] with t ht
    simp [max_eq_right (show t ≤ 0 from ht.le)]
  · simp only [max_self]
    have h₁ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^2/2) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const 0 (0 : ℝ)).hasDerivWithinAt.congr_of_mem _ (mem_Iic.mpr le_rfl)
      intro t ht
      simp [max_eq_right ht]
    have h₂ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^2/2) 0 (Ici 0) 0 := by
      apply (hd 0).hasDerivWithinAt.congr_of_mem _ (mem_Ici.mpr le_rfl)
      intro t ht
      simp [max_eq_left ht]
    exact (h₁.union h₂).hasDerivAt (by simp)
  · rw [max_eq_left ha.le]
    apply (hd a).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds ha] with t ht
    simp [max_eq_left (show 0 ≤ t from ht.le)]

private theorem score_term (c : ℝ) {z : ℝ} (hc : 0 < c) :
    z * Huber.clip c z = z^2 - |z| * max (|z|-c) 0 := by
  by_cases h : |z| ≤ c
  · obtain ⟨hl,hr⟩ := abs_le.mp h
    rw [Huber.clip, min_eq_right hr, max_eq_right hl, max_eq_right (sub_nonpos.mpr h)]
    ring
  · rw [max_eq_left (sub_nonneg.mpr (le_of_not_ge h))]
    rcases le_or_gt 0 z with hz | hz
    · rw [abs_of_nonneg hz] at h ⊢
      rw [Huber.clip, min_eq_left (le_of_not_ge h), max_eq_right (by linarith : -c ≤ c)]
      ring
    · rw [abs_of_neg hz] at h ⊢
      rw [Huber.clip, min_eq_right (by linarith : z ≤ c),
        max_eq_left (by linarith [lt_of_not_ge h] : z ≤ -c)]
      ring

private theorem scale_term_deriv {c w d : ℝ} (hc : 0 < c) (hw : 0 < w) :
    HasDerivAt (fun t ↦ Huber.rho c (t*d))
      ((w*d)*Huber.clip c (w*d)/w) w := by
  have hg := ((hasDerivAt_id w).mul_const |d|).sub_const c
  have h₁ := (max_sq_deriv (w*|d|-c)).comp w hg
  have h₂ := (((hasDerivAt_id w).mul_const d).pow 2).div_const 2
  have hd := h₂.sub h₁
  have he : (2 * (w*d)^1 * (1*d))/2 - max (w*|d|-c) 0 * (1*|d|) =
      (w*d)*Huber.clip c (w*d)/w := by
    rw [score_term c hc, abs_mul, abs_of_pos hw]
    field_simp
  rw [← he]
  apply hd.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hw] with t ht
  have hpos : 0 < t := ht
  symm
  change (t*d)^2/2 - (max (t*|d|-c) 0)^2/2 = Huber.rho c (t*d)
  have hab : |t*d| = t*|d| := by rw [abs_mul, abs_of_pos hpos]
  rw [Huber.rho_eq_piecewise hc.le, ← hab]
  split_ifs with h
  · rw [max_eq_right (sub_nonpos.mpr h)]
    ring
  · rw [max_eq_left (sub_nonneg.mpr (le_of_not_ge h)), ← sq_abs (t*d)]
    ring

private theorem normalized_transfer {n : ℕ} (x : Fin n → ℝ) {c m s : ℝ}
    (hc : 0 < c) (hs : 0 < s) :
    logLikelihood x c m s = Huber.logLik c x (m,s) - n * log (normalizer c) := by
  have hz : 0 < normalizer c := by
    have hi : 0 ≤ coreIntegral c :=
      intervalIntegral.integral_nonneg_of_forall hc.le (fun _ ↦ (exp_pos _).le)
    change 0 < 2 * coreIntegral c + 2 * kernel c / c
    exact add_pos_of_nonneg_of_pos (mul_nonneg (by norm_num) hi)
      (div_pos (mul_pos (by norm_num) (exp_pos _)) hc)
  unfold logLikelihood Huber.logLik LocationScale.logLik
  simp only [log_mul hs.ne' hz.ne', neg_add_rev]
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  ring

private theorem normalized_joint_exists {n : ℕ} {x : Fin n → ℝ}
    (hx : LocationScale.Nonconstant x) {c : ℝ} (hc : 0 < c) :
    ∃ p ∈ LocationScale.domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2)
      LocationScale.domain p := by
  obtain ⟨p,hp,hm⟩ := Huber.joint_exists hc hx
  refine ⟨p,hp,fun q hq ↦ ?_⟩
  change logLikelihood x c q.1 q.2 ≤ logLikelihood x c p.1 p.2
  rw [normalized_transfer x hc hq.2, normalized_transfer x hc hp.2]
  exact sub_le_sub_right (hm hq) _

private theorem nuisance_scores {n : ℕ} (x : Fin n → ℝ) {c m s : ℝ}
    (hc : 0 < c) (hs : 0 < s)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2)
      LocationScale.domain (m,s)) :
    let z := fun i ↦ (x i-m)/s
    (∑ i, Huber.clip c (z i)) = 0 ∧ (∑ i, z i * Huber.clip c (z i)) = n := by
  intro z
  constructor
  · apply (Huber.mem_locationMaximizers_iff hc hs x m).mp
    intro t _
    have h := hm (show (t,s) ∈ LocationScale.domain from ⟨mem_univ _,hs⟩)
    change logLikelihood x c t s ≤ logLikelihood x c m s at h
    change Huber.logLik c x (t,s) ≤ Huber.logLik c x (m,s)
    rw [normalized_transfer x hc hs, normalized_transfer x hc hs] at h
    exact (sub_le_sub_iff_right _).mp h
  · let w := s⁻¹
    have hw : 0 < w := inv_pos.mpr hs
    let f (t : ℝ) := ∑ i, (log t - Huber.rho c (t*(x i-m)))
    have hf (t : ℝ) : f t = Huber.logLik c x (m,t⁻¹) := by
      simp [f, Huber.logLik, LocationScale.logLik, log_inv, div_inv_eq_mul,
        mul_comm t]
    have hmax : IsMaxOn f (Ioi 0) w := by
      intro t ht
      change f t ≤ f w
      rw [hf, hf, show w⁻¹ = s from inv_inv s]
      have h := hm (show (m,t⁻¹) ∈ LocationScale.domain from ⟨mem_univ _,inv_pos.mpr ht⟩)
      change logLikelihood x c m t⁻¹ ≤ logLikelihood x c m s at h
      rw [normalized_transfer x hc (inv_pos.mpr ht), normalized_transfer x hc hs] at h
      exact (sub_le_sub_iff_right _).mp h
    have hd := HasDerivAt.fun_sum (u := Finset.univ)
      (fun i _ ↦ (hasDerivAt_log hw.ne').sub (scale_term_deriv (d := x i-m) hc hw))
    have hzero := (hmax.isLocalMax (Ioi_mem_nhds hw)).hasDerivAt_eq_zero hd
    change ∑ i, (w⁻¹ - (w*(x i-m))*Huber.clip c (w*(x i-m))/w) = 0 at hzero
    have hzw (i : Fin n) : w*(x i-m) = z i := by simp [z,w,div_eq_inv_mul]
    simp_rw [hzw, ← one_div w, ← sub_div, ← Finset.sum_div] at hzero
    have hsum := (div_eq_zero_iff.mp hzero).resolve_right hw.ne'
    have hsum' : (n : ℝ) - (∑ i, z i * Huber.clip c (z i)) = 0 := by
      simpa only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
        Fintype.card_fin, nsmul_eq_mul, mul_one] using hsum
    exact (sub_eq_zero.mp hsum').symm

private theorem stationary_shape_score {n : ℕ} {x : Fin n → ℝ}
    (hx : LocationScale.Nonconstant x) {c m s : ℝ} (hc : 0 < c) (hs : 0 < s)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2)
      LocationScale.domain (m,s))
    (hd : HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood x t q.1 q.2) ''
      LocationScale.domain)) 0 c) :
    (∑ i, max (|(x i-m)/s|-c) 0) = n * (analyticShare c/c) := by
  have hp : (m,s) ∈ LocationScale.domain := ⟨mem_univ _,hs⟩
  let f (t : ℝ) := logLikelihood x t m s
  let P (t : ℝ) := sSup ((fun q : ℝ × ℝ ↦ logLikelihood x t q.1 q.2) '' LocationScale.domain)
  have he : P c = f c := (hm.isLUB hp).csSup_eq ⟨_,mem_image_of_mem _ hp⟩
  have hmin : IsMinOn (fun t ↦ P t - f t) (Ioi 0) c := by
    intro t ht
    change P c - f c ≤ P t - f t
    rw [he, sub_self]
    obtain ⟨q,hq,hmax⟩ := normalized_joint_exists hx ht
    change 0 ≤ sSup _ - _
    have hsup : P t = logLikelihood x t q.1 q.2 :=
      (hmax.isLUB hq).csSup_eq ⟨_,mem_image_of_mem _ hq⟩
    change 0 ≤ P t - f t
    rw [hsup]
    exact sub_nonneg.mpr (hmax hp)
  have h := (hmin.isLocalMin (Ioi_mem_nhds hc)).hasDerivAt_eq_zero
    (hd.sub (held_location_scale_hasDerivAt x m hs hc))
  rw [share_eq hc] at h
  linarith

private def tailSign {n : ℕ} (e : Fin n → Bool) (i : Fin n) : ℝ :=
  if e i then 1 else -1

private theorem sum_split {n : ℕ} (C : Finset (Fin n)) (f : Fin n → ℝ) :
    (∑ i, f i) = (∑ i ∈ C, f i) + ∑ i ∈ Finset.univ \ C, f i := by
  rw [add_comm, Finset.sum_sdiff (Finset.subset_univ C)]

private def patternA {n : ℕ} (x : Fin n → ℝ) (C : Finset (Fin n)) (e : Fin n → Bool) :=
  let a := (∑ i ∈ C, x i) / C.card
  ∑ i ∈ Finset.univ \ C, tailSign e i * (x i-a)

private def patternQ {n : ℕ} (x : Fin n → ℝ) (C : Finset (Fin n)) :=
  let a := (∑ i ∈ C, x i) / C.card
  ∑ i ∈ C, (x i-a)^2

private def patternB {n : ℕ} (C : Finset (Fin n)) (e : Fin n → Bool) : ℝ :=
  ((Finset.univ \ C).card : ℝ) + (∑ i ∈ Finset.univ \ C, tailSign e i)^2 / C.card

private def patternRoots {n : ℕ} (x : Fin n → ℝ)
    (C : Finset (Fin n)) (e : Fin n → Bool) : Set ℝ :=
  let Q := patternQ x C
  let A := patternA x C e
  let B := patternB C e
  if C = ∅ then {c ∈ Ioi (0 : ℝ) | analyticShare c+c^2-1 = 0}
  else if A ≠ 0 ∧ 0 < B then
    {c ∈ Ioi (0 : ℝ) | Q*(c^2*B+n*analyticShare c)^2 +
      A^2*c^2*(c^2*B+n*analyticShare c-n) = 0}
  else ∅

private theorem patternRoots_finite {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (C : Finset (Fin n)) (e : Fin n → Bool) : (patternRoots x C e).Finite := by
  unfold patternRoots
  dsimp only
  split_ifs with _ h
  · exact tail_roots_finite
  · exact core_roots_finite (by unfold patternQ; positivity) h.1 h.2 (by exact_mod_cast hn)
  · exact finite_empty

private theorem stationarity_in_pattern {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {c m s : ℝ} (hc : 0 < c) (hs : 0 < s)
    (hl : (∑ i, Huber.clip c ((x i-m)/s)) = 0)
    (hscale : (∑ i, ((x i-m)/s) * Huber.clip c ((x i-m)/s)) = n)
    (hshape : (∑ i, max (|(x i-m)/s|-c) 0) = n*(analyticShare c/c)) :
    ∃ C : Finset (Fin n), ∃ e : Fin n → Bool, c ∈ patternRoots x C e := by
  classical
  let z i := (x i-m)/s
  let C := Finset.univ.filter (fun i ↦ |z i| ≤ c)
  let T := Finset.univ \ C
  let e (i : Fin n) := decide (0 ≤ z i)
  let a := (∑ i ∈ C, x i) / (C.card : ℝ)
  let E := ∑ i ∈ T, tailSign e i
  let v := (a-m)/s
  let A := patternA x C e
  let B := patternB C e
  let Q := patternQ x C
  let N : ℝ := n
  have hN : 0 < N := by change 0 < (n : ℝ); exact_mod_cast hn
  have hcase (i : Fin n) (hi : i ∈ C) : |z i| ≤ c := (Finset.mem_filter.mp hi).2
  have htail (i : Fin n) (hi : i ∈ T) : c < |z i| := by
    have hi' := (Finset.mem_sdiff.mp hi).2
    simpa [C, not_le] using hi'
  have hcore (i : Fin n) (hi : i ∈ C) : Huber.clip c (z i) = z i := by
    obtain ⟨ha,hb⟩ := abs_le.mp (hcase i hi)
    rw [Huber.clip, min_eq_right hb, max_eq_right ha]
  have hsign (i : Fin n) : tailSign e i * z i = |z i| := by
    by_cases hi : 0 ≤ z i
    · simp [tailSign,e,hi,abs_of_nonneg hi]
    · simp [tailSign,e,hi,abs_of_neg (lt_of_not_ge hi)]
  have hclip (i : Fin n) (hi : i ∈ T) : Huber.clip c (z i) = c * tailSign e i := by
    by_cases h : 0 ≤ z i
    · have hz := htail i hi
      rw [abs_of_nonneg h] at hz
      simp [Huber.clip,tailSign,e,h,min_eq_left hz.le,max_eq_right (show -c ≤ c by linarith)]
    · have hz := htail i hi
      rw [abs_of_neg (lt_of_not_ge h)] at hz
      simp [Huber.clip,tailSign,e,h,min_eq_right (show z i ≤ c by linarith),
        max_eq_left (show z i ≤ -c by linarith)]
  have hS : ∑ i ∈ T, (|z i|-c) = N*(analyticShare c/c) := by
    change (∑ i, max (|z i|-c) 0) = _ at hshape
    rw [sum_split C] at hshape
    rw [Finset.sum_congr rfl (fun i hi ↦ max_eq_right (sub_nonpos.mpr (hcase i hi))),
      Finset.sum_const_zero, zero_add,
      Finset.sum_congr rfl (fun i hi ↦ max_eq_left (sub_nonneg.mpr (htail i hi).le))] at hshape
    exact hshape
  have hLoc : (∑ i ∈ C, z i) + c*E = 0 := by
    change (∑ i, Huber.clip c (z i)) = 0 at hl
    rw [sum_split C, Finset.sum_congr rfl hcore, Finset.sum_congr rfl hclip,
      ← Finset.mul_sum] at hl
    exact hl
  have hScale : (∑ i ∈ C, (z i)^2) + c * (∑ i ∈ T, |z i|) = N := by
    change (∑ i, z i * Huber.clip c (z i)) = N at hscale
    rw [sum_split C] at hscale
    have h₁ (i : Fin n) (hi : i ∈ C) : z i * Huber.clip c (z i) = (z i)^2 := by
      rw [hcore i hi, pow_two]
    have h₂ (i : Fin n) (hi : i ∈ T) : z i * Huber.clip c (z i) = c*|z i| := by
      rw [hclip i hi, ← hsign i]
      ring
    rw [Finset.sum_congr rfl h₁, Finset.sum_congr rfl h₂, ← Finset.mul_sum] at hscale
    exact hscale
  refine ⟨C,e,?_⟩
  by_cases hEmpty : C = ∅
  · simp only [patternRoots,hEmpty,ite_true,mem_ofPred_eq]
    refine ⟨hc,?_⟩
    have hsC : (T.card : ℝ) = N := by simp [T,hEmpty,N]
    simp only [hEmpty, Finset.sum_empty, zero_add] at hScale
    rw [Finset.sum_sub_distrib, Finset.sum_const, nsmul_eq_mul, hsC] at hS
    have he : c*(∑ i ∈ T, |z i|) - N*c^2 = N*analyticShare c := by
      calc
        _ = c*((∑ i ∈ T, |z i|) - N*c) := by ring
        _ = c*(N*(analyticShare c/c)) := congrArg (fun t : ℝ ↦ c*t) hS
        _ = _ := by field_simp
    have hzero : N*(analyticShare c+c^2-1) = 0 := by nlinarith only [hScale,he]
    exact (mul_eq_zero.mp hzero).resolve_left hN.ne'
  · have hr : 0 < (C.card : ℝ) := by
      exact_mod_cast Finset.card_pos.mpr (Finset.nonempty_iff_ne_empty.mpr hEmpty)
    have hCenter : ∑ i ∈ C, (x i-a) = 0 := by
      rw [Finset.sum_sub_distrib, Finset.sum_const,nsmul_eq_mul, sub_eq_zero]
      exact (mul_div_cancel₀ _ hr.ne').symm
    have hzv (i : Fin n) : z i = (x i-a)/s+v := by dsimp [z,v]; ring
    have hloc : (C.card : ℝ)*v + c*E = 0 := by
      simp_rw [hzv] at hLoc
      rw [Finset.sum_add_distrib, ← Finset.sum_div, hCenter, zero_div, zero_add,
        Finset.sum_const,nsmul_eq_mul] at hLoc
      exact hLoc
    have htail_sum : ∑ i ∈ T, |z i| = A/s + v*E := by
      calc
        _ = ∑ i ∈ T, (tailSign e i*(x i-a)/s + v*tailSign e i) := by
          apply Finset.sum_congr rfl
          intro i _
          rw [← hsign, hzv]
          ring
        _ = _ := by
          rw [Finset.sum_add_distrib, ← Finset.sum_div, ← Finset.mul_sum]; rfl
    have hcore_sq : ∑ i ∈ C, z i ^ 2 = Q/s^2 + C.card * v^2 := by
      calc
        _ = ∑ i ∈ C, ((x i-a)^2/s^2 + (2*v/s)*(x i-a) + v^2) := by
          apply Finset.sum_congr rfl
          intro i _
          rw [hzv]
          field_simp; ring
        _ = _ := by
          rw [Finset.sum_add_distrib, Finset.sum_add_distrib, ← Finset.sum_div,
            ← Finset.mul_sum,hCenter,mul_zero,add_zero,Finset.sum_const,nsmul_eq_mul]; rfl
    have scale : Q/s^2 + c*(A/s) = N := by
      rw [hcore_sq, htail_sum] at hScale
      nlinarith only [hScale, congrArg (fun t : ℝ ↦ v*t) hloc]
    have shape : A/s = c*B + N*(analyticShare c/c) := by
      rw [Finset.sum_sub_distrib, htail_sum, Finset.sum_const,nsmul_eq_mul] at hS
      have hv : v = -(c*E)/(C.card : ℝ) := (eq_div_iff hr.ne').mpr (by linarith only [hloc])
      rw [hv] at hS
      change A/s = c*((T.card : ℝ) + E^2/C.card) + _
      linarith only [hS, show -(c*E)/(C.card : ℝ)*E = -(c*(E^2/C.card)) by ring]
    have hB0 : 0 ≤ B := add_nonneg (Nat.cast_nonneg _) (div_nonneg (sq_nonneg E) hr.le)
    have hR : 0 < c*B + N*(analyticShare c/c) :=
      add_pos_of_nonneg_of_pos (mul_nonneg hc.le hB0)
        (mul_pos hN (div_pos (share_pos c) hc))
    have hA : A ≠ 0 := by
      intro he
      rw [← shape,he,zero_div] at hR
      exact (lt_irrefl _ hR)
    have hT : T.Nonempty := by
      by_contra ht
      have he := Finset.not_nonempty_iff_eq_empty.mp ht
      exact hA (show ∑ i ∈ T, tailSign e i*(x i-a) = 0 by rw [he,Finset.sum_empty])
    have hB : 0 < B :=
      add_pos_of_pos_of_nonneg (by exact_mod_cast Finset.card_pos.mpr hT)
        (div_nonneg (sq_nonneg E) hr.le)
    have hAB : patternA x C e ≠ 0 ∧ 0 < patternB C e := ⟨hA,hB⟩
    simp only [patternRoots, ite_eq_right hEmpty, ite_eq_left hAB, mem_ofPred_eq]
    refine ⟨hc,?_⟩
    let K := c^2*B + N*analyticShare c
    have hK : K = c*(A/s) := by
      rw [shape]
      dsimp [K]
      field_simp
    change Q*K^2 + A^2*c^2*(K-N) = 0
    rw [hK, ← scale]
    field_simp; ring

private theorem stationary_finite {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : LocationScale.Nonconstant x) :
    {c ∈ Ioi (0 : ℝ) | ∃ m s : ℝ, 0 < s ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2) LocationScale.domain (m,s) ∧
      HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood x t q.1 q.2) ''
        LocationScale.domain)) 0 c}.Finite := by
  classical
  have hfin : (⋃ p : Finset (Fin n) × (Fin n → Bool), patternRoots x p.1 p.2).Finite :=
    finite_iUnion fun p ↦ patternRoots_finite hn x p.1 p.2
  apply hfin.subset
  rintro c ⟨hc,m,s,hs,hm,hd⟩
  obtain ⟨hl,hscale⟩ := nuisance_scores x hc hs hm
  obtain ⟨C,e,he⟩ := stationarity_in_pattern hn x hc hs hl hscale
    (stationary_shape_score hx hc hs hm hd)
  exact mem_iUnion.mpr ⟨(C,e),he⟩

/-- The stationary cutoffs on nonconstant data form a finite set.
A finite maximum exists exactly when a stationary conditional fit reaches
the fitted normal and Laplace log likelihoods. Constants are unbounded. -/
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
    let L := fun p : ℝ × (ℝ × ℝ) ↦ logLikelihood x p.1 p.2.1 p.2.2
    let N := Normal.logLik x (Normal.mean x) (Normal.sd x (Normal.mean x))
    let mE := Laplace.lowerMedian x hn
    let E := Laplace.logLik x mE (Laplace.meanAbsDev x mE)
    let Stationary := fun c m s : ℝ ↦ 0 < s ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2) LocationScale.domain (m,s) ∧
      HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood x t q.1 q.2) ''
        LocationScale.domain)) 0 c
    let Varies := ∃ i j, x i ≠ x j
    ((∃ p ∈ D, IsMaxOn L D p) ↔ Varies ∧
      ∃ c > 0, ∃ m s : ℝ, Stationary c m s ∧ max N E ≤ L (c,m,s)) ∧
    (Varies → {c ∈ Ioi (0 : ℝ) | ∃ m s, Stationary c m s}.Finite) ∧
    (¬ Varies → ¬ BddAbove (L '' D)) := by
  intro D L N mE E Stationary Varies
  have h := RBHuber.all_free_comparison hn x
  refine ⟨?_, stationary_finite hn x, ?_⟩
  · exact h.1.trans (and_congr_right fun _ ↦ by
      simp only [Stationary,L,N,E,mE,and_assoc])
  · intro hx
    let j : Fin n := ⟨0,hn⟩
    have he : x = fun _ ↦ x j := funext fun i ↦ not_ne_iff.mp fun hi ↦ hx ⟨i,j,hi⟩
    dsimp only [L]
    rw [he]
    exact (all_free_constant_failure hn (x j)).1

end

end UnivariateML.MC1Huber

end
