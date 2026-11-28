module

public import UnivariateML.Family.Student2Slash
public import UnivariateML.Family.StudentSlash
public import UnivariateML.Family.SkewLSSlash
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Generic.AE4Analytic
public import UnivariateML.Family.AE5Lomax

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-! Slash uniqueness on fixed-count sample charts, with the positive-scale
likelihood expressed by an analytic divided difference through zero. -/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.StudentSlash UnivariateML.SkewLSSlash

namespace UnivariateML.AE11Slash

noncomputable section

private def shape : ℝ → ℝ := dslope (fun t : ℝ ↦ 1 - exp (-t)) 0

private theorem shape_zero : shape 0 = 1 := by
  have h : HasDerivAt (fun t : ℝ ↦ 1 - exp (-t)) 1 0 := by
    simpa using (((hasDerivAt_id (0 : ℝ)).neg.exp).const_sub (1 : ℝ))
  simp [shape, dslope_same, h.deriv]

private theorem shape_off {t : ℝ} (ht : t ≠ 0) : shape t = (1 - exp (-t)) / t := by
  simp [shape, dslope_of_ne _ ht, slope_def_field]

private theorem shape_pos {t : ℝ} (ht : 0 ≤ t) : 0 < shape t := by
  rcases ht.eq_or_lt with h | h
  · rw [← h, shape_zero]; exact zero_lt_one
  · rw [shape_off h.ne']
    exact div_pos (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos h))) h

private theorem density_shape (r : ℝ) {s : ℝ} (hs : 0 < s) :
    density r s = (1 / sqrt (2 * π)) / (2 * s) * shape (r^2 / (2 * s^2)) := by
  by_cases h : r = 0
  · simp [h, density, shape_zero]
  · rw [shape_off (by positivity)]
    simp only [density, ite_eq_right h]
    field_simp

private theorem density_pos (r : ℝ) {s : ℝ} (hs : 0 < s) : 0 < density r s := by
  rw [density_shape r hs]
  exact mul_pos (by positivity) (shape_pos (by positivity))

private theorem analytic_log_density {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {m s y : E → ℝ} {z : E} (hm : AnalyticAt ℝ m z) (hs : AnalyticAt ℝ s z)
    (hy : AnalyticAt ℝ y z) (hpos : 0 < s z) :
    AnalyticAt ℝ (fun u ↦ log (density (y u - m u) (s u))) z := by
  let arg (u : E) := (y u - m u)^2 / (2 * (s u)^2)
  have ha : AnalyticAt ℝ arg z :=
    ((hy.sub hm).pow 2).div (analyticAt_const.mul (hs.pow 2)) (by positivity)
  have hshape : AnalyticAt ℝ shape (arg z) := by
    unfold shape
    exact (by fun_prop : AnalyticAt ℝ (fun t : ℝ ↦ 1 - exp (-t)) _).dslope 0
  have hnorm : AnalyticAt ℝ (fun u ↦ (1 / sqrt (2 * π)) / (2 * s u)) z :=
    analyticAt_const.div (analyticAt_const.mul hs) (by positivity)
  have hprod : AnalyticAt ℝ (fun u : E ↦ (1 / sqrt (2 * π)) / (2 * s u) * shape (arg u)) z :=
    hnorm.mul (hshape.comp ha)
  have hlog := (analyticAt_log
    (mul_pos (by positivity : 0 < (1 / sqrt (2 * π)) / (2 * s z))
      (shape_pos (show 0 ≤ arg z from by dsimp [arg]; positivity)))).comp (x := z) (f := fun u : E ↦ (1 / sqrt (2 * π)) / (2 * s u) * shape (arg u)) hprod
  apply hlog.congr
  filter_upwards [hs.continuousAt.eventually (Ioi_mem_nhds hpos)] with u hu
  rw [density_shape _ (show 0 < s u from hu)]
  rfl

private theorem log_likelihood {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    log (likelihood x m s) = ∑ i, log (density (x i - m) s) := by
  unfold likelihood
  rw [Real.log_prod]
  intro i _
  exact (density_pos _ hs).ne'

private theorem log_expanded {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (m : ℝ) {s : ℝ} (hs : 0 < s) :
    log (likelihood (AE5Lomax.expanded w x) m s) =
      ∑ i, (w i : ℝ) * log (density (x i - m) s) := by
  classical
  rw [log_likelihood _ _ hs]
  calc
    _ = ∑ j : Σ i, Fin (w i), log (density (x j.1 - m) s) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _
        (fun j ↦ by simp [AE5Lomax.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem ae_finite {d n : ℕ} (hn : d + d < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (m s : (Fin d → ℝ) → ℝ)
    (hm : ∀ p, AnalyticAt ℝ m p) (hs : ∀ p, AnalyticAt ℝ s p)
    (hinj : Function.Injective (fun p ↦ (m p, s p))) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      0 < s p → 0 < s q →
      IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) (m r) (s r)) {r | 0 < s r} p →
      IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) (m r) (s r)) {r | 0 < s r} q →
      p = q := by
  let A : Set (Fin d → ℝ) := {p | 0 < s p}
  let L (z : (Fin d → ℝ) × ℝ) := log (density (z.2 - m z.1) (s z.1))
  have hA : IsOpen A := isOpen_lt continuous_const
    (continuous_iff_continuousAt.mpr fun p ↦ (hs p).continuousAt)
  have hU : IsOpen (A ×ˢ (univ : Set ℝ)) := hA.prod isOpen_univ
  have hL : AnalyticOnNhd ℝ L (A ×ˢ (univ : Set ℝ)) :=
    fun z hz ↦ analytic_log_density ((hm z.1).comp analyticAt_fst)
      ((hs z.1).comp analyticAt_fst) analyticAt_snd hz.1
  have hscore (p : Fin d → ℝ) (hp : p ∈ A) (t : ℝ) :
      AE5Weighted.score L p t = Student2Slash.spatialScore (m p) (s p) t := by
    have h : HasDerivAt (fun y ↦ L (p, y)) (AE5Weighted.score L p t) t :=
      (hL (p,t) ⟨hp, mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt t
        ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
    exact h.deriv.symm
  have hconn (p q : Fin d → ℝ) :
      IsPreconnected {t : ℝ | (p,t) ∈ A ×ˢ (univ : Set ℝ) ∧ (q,t) ∈ A ×ˢ univ} := by
    by_cases h : p ∈ A ∧ q ∈ A
    · convert isPreconnected_univ (α := ℝ) using 1
      ext t
      simp [h.1, h.2]
    · convert isPreconnected_empty (α := ℝ) using 1
      ext t
      simp [h]
  have hi (p q : Fin d → ℝ) (hne : p ≠ q)
      (h : ∃ t, (p,t) ∈ A ×ˢ (univ : Set ℝ) ∧ (q,t) ∈ A ×ˢ univ) :
      ∃ t, (p,t) ∈ A ×ˢ (univ : Set ℝ) ∧ (q,t) ∈ A ×ˢ univ ∧
        AE5Weighted.score L p t ≠ AE5Weighted.score L q t := by
    obtain ⟨t, hp, hq⟩ := h
    by_contra! hh
    apply hne
    apply hinj
    have he := (Student2Slash.slash_spatial_score_separation hp.1 hq.1).2 (fun u ↦ by
      rw [← hscore p hp.1, ← hscore q hq.1]
      exact hh u ⟨hp.1, mem_univ _⟩ ⟨hq.1, mem_univ _⟩)
    exact Prod.ext he.1 he.2
  have hwinner (x : Fin n → ℝ) (p : Fin d → ℝ) (hp : p ∈ A)
      (hmax : IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) (m r) (s r)) A p) :
      UniqueAE.Winner (AE3WeightedChart.domain (A ×ˢ (univ : Set ℝ)))
        (AE3WeightedChart.likelihood L (fun _ ↦ 0) w) x p := by
    refine ⟨fun i ↦ ⟨hp, mem_univ _⟩, fun q hq ↦ ?_⟩
    have hn0 : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
    have hq' : q ∈ A := (hq (Classical.choice hn0)).1
    have hpos : 0 < likelihood (AE5Lomax.expanded w x) (m q) (s q) :=
      Finset.prod_pos fun i _ ↦ density_pos _ hq'
    have he := Real.log_le_log hpos (hmax hq')
    simpa [AE3WeightedChart.likelihood, L, log_expanded w x _ hp, log_expanded w x _ hq'] using he
  filter_upwards [AE5Weighted.ae_unique_of_identifiable_germs hn hU hL
    (c := fun _ ↦ 0) continuousOn_const hconn hi w hw] with x hx p q hp hq hmp hmq
  exact hx p q (hwinner x p hp hmp) (hwinner x q hq hmq)

private theorem card_expanded_pos {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) : 0 < Fintype.card (Σ i, Fin (w i)) := by
  let i : Fin n := ⟨0, hn⟩
  let : Nonempty (Σ i, Fin (w i)) := ⟨⟨i, ⟨0, hw i⟩⟩⟩
  exact Fintype.card_pos


private theorem shape_strictAnti : StrictAntiOn shape (Ici 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ici 0)
  · exact (continuous_iff_continuousAt.mpr fun x ↦
      ((by fun_prop : AnalyticAt ℝ (fun t : ℝ ↦ 1 - exp (-t)) x).dslope 0).continuousAt
        ).continuousOn
  · intro t ht
    rw [interior_Ici] at ht
    have ht' : 0 < t := ht
    have hd : HasDerivAt (fun t : ℝ ↦ (1 - exp (-t))/t)
        ((exp (-t)*t-(1-exp (-t)))/t^2) t := by
      convert ((((hasDerivAt_id t).neg.exp).const_sub (1:ℝ)).div
        (hasDerivAt_id t) ht'.ne') using 1 <;> first | rfl | simp
    have he : shape =ᶠ[𝓝 t] (fun t : ℝ ↦ (1 - exp (-t))/t) := by
      filter_upwards [Ioi_mem_nhds ht'] with u hu
      exact shape_off (ne_of_gt hu)
    rw [(hd.congr_of_eventuallyEq he).deriv]
    apply div_neg_of_neg_of_pos _ (by positivity)
    have h := Real.add_one_lt_exp ht'.ne'
    have H : exp (-t)*(1+t) < 1 := by
      rw [exp_neg, inv_mul_lt_iff₀ (exp_pos _), mul_one]
      linarith
    linarith

private theorem density_lt_of_sq_lt {r t s : ℝ} (hs : 0 < s) (h : r^2 < t^2) :
    density t s < density r s := by
  rw [density_shape _ hs, density_shape _ hs]
  apply mul_lt_mul_of_pos_left _ (by positivity)
  exact shape_strictAnti (mem_Ici.mpr (by positivity)) (mem_Ici.mpr (by positivity))
    (div_lt_div_of_pos_right h (by positivity))

private theorem stationary_list {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N)
    {s : ℝ} (hs : 0 < s) :
    let L := fun m ↦ likelihood x m s
    let hull := Icc (sInf (range x)) (sSup (range x))
    let R := {m ∈ hull | deriv (fun t ↦ log (L t)) m = 0}
    R.Finite ∧ ∀ m, IsMaxOn L univ m ↔ m ∈ R ∧ ∀ r ∈ R, L r ≤ L m := by
  dsimp only
  let L := fun m ↦ likelihood x m s
  let H := fun m ↦ log (L m)
  let lo := sInf (range x)
  let hi := sSup (range x)
  let R := {m ∈ Icc lo hi | deriv H m = 0}
  have hA : AnalyticOnNhd ℝ H univ := by
    intro m _
    change AnalyticAt ℝ (fun t ↦ log (likelihood x t s)) m
    simp_rw [log_likelihood x _ hs]
    exact Finset.analyticAt_fun_sum _ fun i _ ↦
      analytic_log_density analyticAt_id analyticAt_const analyticAt_const hs
  have hD : AnalyticOnNhd ℝ (deriv H) univ := fun m hm ↦ (hA m hm).deriv
  have hLPos (m : ℝ) : 0 < L m := Finset.prod_pos fun _ _ ↦ density_pos _ hs
  refine ⟨?_, ?_⟩
  · rcases hD.eqOn_zero_or_eventually_ne_zero_of_preconnected isPreconnected_univ with he | he
    · have hc (a b : ℝ) : H a = H b := is_const_of_deriv_eq_zero
        (fun m ↦ (hA m (mem_univ _)).differentiableAt)
        (fun m ↦ he (mem_univ m)) a b
      have hL (a : ℝ) : L a = L 0 :=
        log_injOn_pos (hLPos a) (hLPos 0) (hc a 0)
      have ht := (held_scale_attainment x hN hs).2.2
      rw [show (fun m ↦ likelihood x m s) = fun _ ↦ L 0 from funext hL] at ht
      exact False.elim ((hLPos 0).ne' (tendsto_nhds_unique tendsto_const_nhds ht))
    · have hh : {m | deriv H m ≠ 0} ∈ codiscreteWithin (univ : Set ℝ) := he
      have hk := (isCompact_Icc (a := lo) (b := hi)).finite_sdiff_of_mem_codiscreteWithin
        (Filter.codiscreteWithin_mono (subset_univ (Icc lo hi)) hh)
      change R.Finite
      rwa [show Icc lo hi \ {m | deriv H m ≠ 0} = R from by
        ext m; simp [R, and_assoc]] at hk
  · have hfin := Set.finite_range x
    have hLo (i : Fin N) : lo ≤ x i := csInf_le hfin.bddBelow (mem_range_self _)
    have hHi (i : Fin N) : x i ≤ hi := le_csSup hfin.bddAbove (mem_range_self _)
    have hIn (m : ℝ) (hm : IsMaxOn L univ m) : m ∈ R := by
      have hH : IsMaxOn H univ m := fun a _ ↦ Real.log_le_log (hLPos a) (hm (mem_univ a))
      have hz : deriv H m = 0 :=
        (hH.isLocalMax (univ_mem : univ ∈ 𝓝 m)).deriv_eq_zero
      refine ⟨⟨?_,?_⟩,hz⟩
      · by_contra! h
        have hlt : L m < L lo := by
          apply Finset.prod_lt_prod_of_nonempty₀
          · exact fun i _ ↦ density_pos _ hs
          · intro i _
            apply density_lt_of_sq_lt hs
            have hh := hLo i
            nlinarith
          · exact ⟨⟨0,hN⟩,Finset.mem_univ _⟩
        exact hlt.not_ge (hm (mem_univ lo))
      · by_contra! h
        have hlt : L m < L hi := by
          apply Finset.prod_lt_prod_of_nonempty₀
          · exact fun i _ ↦ density_pos _ hs
          · intro i _
            apply density_lt_of_sq_lt hs
            have hh := hHi i
            nlinarith
          · exact ⟨⟨0,hN⟩,Finset.mem_univ _⟩
        exact hlt.not_ge (hm (mem_univ hi))
    intro m
    refine ⟨fun hm ↦ ⟨hIn m hm, fun r _ ↦ hm (mem_univ r)⟩, ?_⟩
    rintro ⟨hm,hr⟩
    obtain ⟨p,hp⟩ := (held_scale_attainment x hN hs).1
    exact fun r _ ↦ (hp (mem_univ r)).trans (hr p (hIn p hp))

/-- At held positive scale the expanded sample always has a maximizer.
On each positive fixed-count chart with at least three levels that
maximizer is almost everywhere unique. The reflected examples include
an open two-observation region. -/
theorem held_scale {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (s : ℝ) (hs : 0 < s) :
    (0 < n → ∀ x : Fin n → ℝ,
      let X := AE5Lomax.expanded w x
      let L := fun m ↦ likelihood X m s
      let R := {m ∈ Icc (sInf (range X)) (sSup (range X)) |
        deriv (fun t ↦ log (L t)) m = 0}
      (∃ m, IsMaxOn L univ m) ∧ R.Finite ∧
        ∀ m, IsMaxOn L univ m ↔ m ∈ R ∧ ∀ r ∈ R, L r ≤ L m) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! m,
      IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) r s) univ m) ∧
    (∀ b h : ℝ, 4*s < h → ∃ m : ℝ, m ≠ b ∧
      IsMaxOn (fun u ↦ likelihood ![b-h,b+h] u s) univ m ∧
      IsMaxOn (fun u ↦ likelihood ![b-h,b+h] u s) univ (2*b-m)) ∧
    (∃ m : ℝ, m ≠ -m ∧
      IsMaxOn (fun u ↦ likelihood ![-100,100] u 1) univ m ∧
      IsMaxOn (fun u ↦ likelihood ![-100,100] u 1) univ (-m)) := by
  have hatt (hn : 0 < n) (x : Fin n → ℝ) := held_scale_attainment
    (AE5Lomax.expanded w x) (card_expanded_pos hn w hw) hs |>.1
  refine ⟨(fun hn x ↦ ⟨hatt hn x,
    stationary_list _ (card_expanded_pos hn w hw) hs⟩), (fun hn ↦ ?_),
    (fun _ _ hh ↦ Student2Slash.held_scale_open_reflected_maxima hs hh),
    Student2Slash.held_scale_reflected_maxima_100⟩
  have hae := ae_finite (d := 1) (n := n) (by omega) w hw (fun p ↦ p 0) (fun _ ↦ s)
    (fun p ↦ (ContinuousLinearMap.proj 0 : (Fin 1 → ℝ) →L[ℝ] ℝ).analyticAt p)
    (fun _ ↦ analyticAt_const) (by
      intro p q h
      funext i
      fin_cases i
      exact congrArg Prod.fst h)
  filter_upwards [hae] with x hx
  obtain ⟨m, hm⟩ := hatt (by omega) x
  refine ⟨m, hm, fun k hk ↦ ?_⟩
  have hu := hx (fun _ ↦ k) (fun _ ↦ m) hs hs
    (fun r _ ↦ hk (show r 0 ∈ univ from trivial))
    (fun r _ ↦ hm (show r 0 ∈ univ from trivial))
  exact congrFun hu 0

private def domain : Set (ℝ × ℝ) := univ ×ˢ Ioi 0

private def kernel (z : (ℝ × ℝ) × ℝ) : ℝ :=
  log (density (z.2 - z.1.1) z.1.2)

private theorem analytic_kernel :
    AnalyticOnNhd ℝ kernel (domain ×ˢ (univ : Set ℝ)) := by
  intro z hz
  exact analytic_log_density (analyticAt_fst.comp analyticAt_fst)
    (analyticAt_snd.comp analyticAt_fst) analyticAt_snd hz.1.2

private theorem has_score {p : ℝ × ℝ} (hp : p ∈ domain) (t : ℝ) :
    HasDerivAt (fun y ↦ kernel (p,y)) (AE5Weighted.score kernel p t) t :=
  (analytic_kernel (p,t) ⟨hp, mem_univ _⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt t
    ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))

private theorem winner_of_max {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (x : Fin n → ℝ)
    (p : ℝ × ℝ) (hp : p ∈ domain)
    (hm : IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) r.1 r.2) domain p) :
    UniqueAE.Winner (AE3WeightedChart.domain (domain ×ˢ (univ : Set ℝ)))
      (AE3WeightedChart.likelihood kernel (fun _ ↦ 0) w) x p := by
  refine ⟨fun _ ↦ ⟨hp, mem_univ _⟩, fun q hq ↦ ?_⟩
  have hq' : q ∈ domain := (hq ⟨0,hn⟩).1
  have hpos : 0 < likelihood (AE5Lomax.expanded w x) q.1 q.2 :=
    Finset.prod_pos fun _ _ ↦ density_pos _ hq'.2
  have he := Real.log_le_log hpos (hm hq')
  simpa [AE3WeightedChart.likelihood, kernel, log_expanded w x _ hp.2,
    log_expanded w x _ hq'.2] using he

private def peakConstant : ℝ := 1 / sqrt (2 * π)

private theorem peakConstant_pos : 0 < peakConstant := by unfold peakConstant; positivity

private def collapseLog {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (x : Fin n → ℝ) : ℝ :=
  (w j : ℝ) * log (peakConstant / 2) +
    ∑ i ∈ Finset.univ.erase j, (w i : ℝ) * log (peakConstant / (x i - x j)^2)

private def separated {n : ℕ} (j : Fin n) : Set (Fin n → ℝ) :=
  {x | ∀ i, i ≠ j → x i ≠ x j}

private theorem separated_open {n : ℕ} (j : Fin n) : IsOpen (separated j) := by
  classical
  have he : separated j = ⋂ i ∈ Finset.univ.erase j, {x : Fin n → ℝ | x i ≠ x j} := by
    ext x
    simp [separated]
  rw [he]
  exact (Finset.univ.erase j).finite_toSet.isOpen_biInter fun i _ ↦
    (isClosed_eq (continuous_apply i) (continuous_apply j)).isOpen_compl

private def collapseDeriv {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i ∈ Finset.univ.erase j, ((w i : ℝ) * (-2 / (x i - x j))) •
    ((ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj j)

private theorem has_collapseDeriv {n : ℕ} (w : Fin n → ℕ) (j : Fin n) {x : Fin n → ℝ}
    (hx : x ∈ separated j) : HasFDerivAt (collapseLog w j) (collapseDeriv w j x) x := by
  unfold collapseLog collapseDeriv
  apply HasFDerivAt.const_add
  apply HasFDerivAt.fun_sum
  intro i hi
  have hne := sub_ne_zero.mpr (hx i (Finset.ne_of_mem_erase hi))
  have hscalar : HasDerivAt (fun t : ℝ ↦ log (peakConstant / t^2))
      (-2 / (x i - x j)) (x i - x j) := by
    have h := ((hasDerivAt_const (x i - x j) peakConstant).div
      ((hasDerivAt_id (x i - x j)).pow 2) (pow_ne_zero 2 hne)).log
      (div_ne_zero peakConstant_pos.ne' (pow_ne_zero 2 hne))
    convert h using 1
    · rfl
    · simp only [id_eq, Pi.pow_apply, Pi.div_apply, Nat.reduceSub, pow_one,
        Nat.cast_ofNat, mul_one, zero_mul, zero_sub]
      field_simp [hne, peakConstant_pos.ne']
  exact (hscalar.const_mul (w i : ℝ)).comp_hasFDerivAt x
    (f := fun y : Fin n → ℝ ↦ y i - y j)
    ((ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj j).hasFDerivAt

private theorem collapseDeriv_continuous {n : ℕ} (w : Fin n → ℕ) (j : Fin n) :
    ContinuousOn (collapseDeriv w j) (separated j) := by
  unfold collapseDeriv
  apply continuousOn_finsetSum
  intro i hi
  have h : ContinuousOn (fun x : Fin n → ℝ ↦ -2 / (x i - x j)) (separated j) :=
    continuousOn_const.div ((continuous_apply i).sub (continuous_apply j)).continuousOn
      (fun x hx ↦ sub_ne_zero.mpr (hx i (Finset.ne_of_mem_erase hi)))
  exact (h.const_mul (w i : ℝ)).smul continuousOn_const

private theorem collapseDeriv_at_other {n : ℕ} (w : Fin n → ℕ) (j i : Fin n) (hij : i ≠ j)
    (x : Fin n → ℝ) :
    collapseDeriv w j x (Pi.single i 1) = (w i : ℝ) * (-2 / (x i - x j)) := by
  classical
  simp only [collapseDeriv, sum_apply, smul_apply,
    sub_apply, ContinuousLinearMap.proj_apply, smul_eq_mul,
    Pi.single_eq_of_ne hij.symm, sub_zero]
  rw [Finset.sum_eq_single i]
  · simp
  · intro k _ hki
    simp [Pi.single_eq_of_ne hki]
  · simp [hij]

private theorem collapse_incidence {n : ℕ} (hn : 5 ≤ n + 1) (j : Fin (n+1)) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, x ∈ separated j → ∀ p ∈ domain,
      ∃ i, AE5Weighted.score kernel p (x (j.succAbove i)) ≠
        -2 / (x (j.succAbove i) - x j) := by
  let P := Fin 3 → ℝ
  let S : Set (P × (Fin n → ℝ)) :=
    {z | 0 < z.1 1 ∧ ∀ i, z.2 i ≠ z.1 2}
  let F (z : P × ℝ) :=
    AE5Weighted.score kernel (z.1 0, z.1 1) z.2 - (-2 / (z.2 - z.1 2))
  have hscore : AnalyticOnNhd ℝ (fun z : (ℝ × ℝ) × ℝ ↦
      AE5Weighted.score kernel z.1 z.2) (domain ×ˢ (univ : Set ℝ)) := by
    intro z hz
    exact ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (ℝ × ℝ) × ℝ)).analyticAt _).comp
      (analytic_kernel.fderiv_of_isOpen ((isOpen_univ.prod isOpen_Ioi).prod isOpen_univ) z hz)
  have h := AE4Analytic.ae_no_analytic_incidence (d := 3) (n := n) (by omega) S F
    (by
      intro z hz i
      have projA (k : Fin 3) : AnalyticAt ℝ (fun y : P × ℝ ↦ y.1 k) (z.1, z.2 i) :=
        ((ContinuousLinearMap.proj k : P →L[ℝ] ℝ).analyticAt _).comp analyticAt_fst
      have hmap := ((projA 0).prod (projA 1)).prod
        (analyticAt_snd : AnalyticAt ℝ Prod.snd (z.1,z.2 i))
      exact ((hscore ((z.1 0,z.1 1),z.2 i)
        ⟨⟨mem_univ _, hz.1⟩, mem_univ _⟩).comp
          (f := fun y : P × ℝ ↦ ((y.1 0,y.1 1),y.2)) hmap).sub
        ((analyticAt_const (v := (-2 : ℝ))).div
          (g := fun y : P × ℝ ↦ y.2 - y.1 2) (analyticAt_snd.sub (projA 2))
          (sub_ne_zero.mpr (hz.2 i))))
    (by
      intro z hz i he
      apply Student2Slash.slash_collapse_score_separated hz.1 (hz.2 i)
      filter_upwards [he] with t ht
      exact (has_score (show (z.1 0,z.1 1) ∈ domain from ⟨mem_univ _, hz.1⟩) t).deriv.trans
        (sub_eq_zero.mp ht))
  have hp := (MeasureTheory.Measure.quasiMeasurePreserving_snd.comp
    (volume_preserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j).quasiMeasurePreserving)
  filter_upwards [hp.ae h] with x hx hs p hpos
  have hx' : ∀ a : P, (a, fun i ↦ x (j.succAbove i)) ∈ S →
      ∃ i, F (a, x (j.succAbove i)) ≠ 0 := hx
  obtain ⟨i, hi⟩ := hx' ![p.1,p.2,x j] ⟨hpos.2, fun i ↦ hs _ (j.succAbove_ne i)⟩
  exact ⟨i, fun he ↦ hi (sub_eq_zero.mpr he)⟩

private theorem ae_collapse_log_ne {n : ℕ} (hn : 5 ≤ n+1) (w : Fin (n+1) → ℕ)
    (hw : ∀ i, 0 < w i) (j : Fin (n+1)) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, x ∈ separated j → ∀ p ∈ domain,
      IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) r.1 r.2) domain p →
      log (likelihood (AE5Lomax.expanded w x) p.1 p.2) ≠ collapseLog w j x := by
  have hopen : IsOpen (domain ×ˢ (univ : Set ℝ)) :=
    (isOpen_univ.prod isOpen_Ioi).prod isOpen_univ
  have hscore : ContinuousOn (fun z : (ℝ × ℝ) × ℝ ↦
      AE5Weighted.score kernel z.1 z.2) (domain ×ˢ (univ : Set ℝ)) :=
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (ℝ × ℝ) × ℝ)).continuous.comp_continuousOn
      (analytic_kernel.fderiv_of_isOpen hopen).continuousOn)
  have hG : ContinuousOn (collapseLog w j) (separated j) := fun x hx ↦
    (has_collapseDeriv w j hx).continuousAt.continuousWithinAt
  have h := AE7Envelope.ae_cross_height hopen analytic_kernel.continuousOn hscore
    (c := fun _ ↦ 0) continuousOn_const (fun p t h ↦ has_score h.1 t)
    w (separated_open j) hG (collapseDeriv_continuous w j) (fun _ hx ↦ has_collapseDeriv w j hx)
  filter_upwards [h, collapse_incidence hn j] with x hx hi hs p hp hm he
  obtain ⟨i, hi⟩ := hi hs p hp
  let k := j.succAbove i
  have hd := hx hs p (winner_of_max (by omega) w x p hp hm) (by
    simpa [AE3WeightedChart.likelihood, kernel, log_expanded w x _ hp.2] using he) k
  rw [collapseDeriv_at_other w j k (j.succAbove_ne i)] at hd
  exact hi (mul_left_cancel₀ (by exact_mod_cast (hw k).ne') hd)

private theorem log_collapse_expanded {n : ℕ} (w : Fin n → ℕ) (j : Fin n)
    (x : Fin n → ℝ) (hx : x ∈ separated j) :
    log (collapseValue (AE5Lomax.expanded w x) (x j)) = collapseLog w j x := by
  classical
  let y := AE5Lomax.expanded w x
  let term (t : ℝ) := if t = x j then peakConstant / 2 else peakConstant / (t - x j)^2
  have hterm (t : ℝ) : 0 < term t := by
    unfold term
    split_ifs with h
    · exact div_pos peakConstant_pos (by norm_num)
    · exact div_pos peakConstant_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr h))
  have he : collapseValue y (x j) = ∏ k, term (y k) := by
    unfold collapseValue term ties
    rw [Finset.prod_ite]
    simp [peakConstant, sub_eq_zero, div_pow]
  change log (collapseValue y (x j)) = _
  rw [he, Real.log_prod (fun k _ ↦ (hterm (y k)).ne')]
  have hsum : (∑ k, log (term (y k))) = ∑ i, (w i : ℝ) * log (term (x i)) := by
    calc
      _ = ∑ k : Σ i, Fin (w i), log (term (x k.1)) :=
        (Fintype.sum_equiv (Fintype.equivFin _) _ _
          (fun k ↦ by simp [y, AE5Lomax.expanded])).symm
      _ = _ := by rw [Fintype.sum_sigma]; simp
  rw [hsum, ← Finset.add_sum_erase _ _ (Finset.mem_univ j)]
  unfold collapseLog
  congr 1
  · simp [term]
  · apply Finset.sum_congr rfl
    intro i hi
    simp [term, hx i (Finset.ne_of_mem_erase hi)]

private theorem critical_is_level {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (hN : 0 < Fintype.card (Σ i, Fin (w i))) (b : ℝ)
    (hb : Fintype.card (Σ i, Fin (w i)) =
      2 * ties (fun k ↦ AE5Lomax.expanded w x k - b)) : ∃ j, x j = b := by
  have ht : 0 < ties (fun k ↦ AE5Lomax.expanded w x k - b) := by omega
  obtain ⟨k, hk⟩ := Finset.card_pos.mp ht
  exact ⟨((Fintype.equivFin (Σ i, Fin (w i))).symm k).1,
    sub_eq_zero.mp (Finset.mem_filter.mp hk).2⟩

private theorem conditional_scale {N : ℕ} (x : Fin N → ℝ) (hN : 0 < N) (b : ℝ)
    (hb : 2 * ties (fun i ↦ x i - b) < N) :
    ∃! s, 0 < s ∧ IsMaxOn (likelihood x b) (Ioi 0) s := by
  have he (s : ℝ) (hs : 0 < s) :
      IsMaxOn (likelihood x b) (Ioi 0) s ↔
        IsMaxOn (SkewLSSlash.logLik (fun i ↦ x i - b)) (Ioi 0) s := by
    have hpos (a : ℝ) (ha : 0 < a) : 0 < likelihood x b a :=
      Finset.prod_pos fun _ _ ↦ density_pos _ ha
    have hL (a : ℝ) (ha : 0 < a) :
        log (likelihood x b a) = SkewLSSlash.logLik (fun i ↦ x i - b) a :=
      log_likelihood x b ha
    refine ⟨fun hm a ha ↦ ?_, fun hm a ha ↦ ?_⟩
    · change SkewLSSlash.logLik (fun i ↦ x i - b) a ≤
        SkewLSSlash.logLik (fun i ↦ x i - b) s
      rw [← hL a ha, ← hL s hs]
      exact Real.log_le_log (hpos a ha) (hm ha)
    · apply (Real.log_le_log_iff (hpos a ha) (hpos s hs)).mp
      rw [hL a ha, hL s hs]
      exact hm ha
  obtain ⟨s,⟨hs,hm⟩,hu⟩ := (held_centre_scale_unique hN _ hb).1
  exact ⟨s,⟨hs,(he s hs).2 hm⟩,fun a ha ↦ hu a ⟨ha.1,(he a ha.1).1 ha.2⟩⟩

/-- Exact joint attainment, almost-everywhere finite uniqueness, and strict
separation from every critical collapse at almost every attaining sample
with at least five distinct levels. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let N := Fintype.card (Σ i, Fin (w i))
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let X := AE5Lomax.expanded w
    let L := fun x p ↦ likelihood (X x) p.1 p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let k := fun x b ↦ ties (fun i ↦ X x i - b)
    (0 < n → ∀ x, (∃ p, M x p) ↔
      (∀ b, 2 * k x b ≤ N) ∧
      ∃ p ∈ D, ∀ b, N = 2 * k x b → collapseValue (X x) b ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, M x p → (∀ q, M x q → q = p) ∧
        ∀ b, N = 2 * k x b → collapseValue (X x) b < L x p) ∧
    (∃ p q : ℝ × ℝ, p.1 < 0 ∧ 0 < q.1 ∧ 0 < p.2 ∧ 0 < q.2 ∧
      IsLocalMax (fun z : ℝ × ℝ ↦ likelihood Student2Slash.offPointSample z.1 z.2) p ∧
      IsLocalMax (fun z : ℝ × ℝ ↦ likelihood Student2Slash.offPointSample z.1 z.2) q) ∧
    (let x := Student2Slash.offPointSample
     collapseValue x 0 < likelihood x (-1/625) (1/5) ∧
       collapseValue x 0 < likelihood x (9/2) (7/2) ∧
       ∀ s > 0, likelihood x 0 s < collapseValue x 0) ∧
    (0 < n → ∀ x b, 2 * k x b < N →
      ∃! s, 0 < s ∧ IsMaxOn (likelihood (X x) b) (Ioi 0) s) ∧
    (0 < n → ∀ x : Fin n → ℝ, ∀ {r : ℕ}, 0 < r → ∀ (d : Fin r → ℝ),
      (∀ i, 0 < d i) → ∀ (e : Fin r × Fin 4 ≃ Fin N) (b : ℝ),
      (∀ i, X x (e (i, 0)) = b ∧ X x (e (i, 1)) = b ∧
        X x (e (i, 2)) = b - d i ∧ X x (e (i, 3)) = b + d i) →
      ¬ ∃ p, M x p) := by
  dsimp only
  refine ⟨fun hn x ↦ ?_, fun hn ↦ ?_, Student2Slash.exact_off_point_local_maxima,
    Student2Slash.exact_off_point_witnesses,
    (fun hn x b hb ↦ conditional_scale _ (card_expanded_pos hn w hw) b hb),
    (fun hn x ↦ (Student2Slash.joint_majority_and_half_failure
      (AE5Lomax.expanded w x) (card_expanded_pos hn w hw)).2.2)⟩
  · rw [joint_attainment_iff (AE5Lomax.expanded w x) (card_expanded_pos hn w hw)]
    constructor
    · rintro ⟨ha,m,s,hs,h⟩
      exact ⟨ha,(m,s),⟨mem_univ _,hs⟩,h⟩
    · rintro ⟨ha,p,hp,h⟩
      exact ⟨ha,p.1,p.2,hp.2,h⟩
  · cases n with
    | zero => omega
    | succ n =>
      have hf := ae_finite (d := 2) (n := n+1) (by omega) w hw
        (fun p ↦ p 0) (fun p ↦ p 1)
        (fun p ↦ (ContinuousLinearMap.proj 0 : (Fin 2 → ℝ) →L[ℝ] ℝ).analyticAt p)
        (fun p ↦ (ContinuousLinearMap.proj 1 : (Fin 2 → ℝ) →L[ℝ] ℝ).analyticAt p) (by
          intro p q h
          funext i
          fin_cases i
          · exact congrArg Prod.fst h
          · exact congrArg Prod.snd h)
      have hc := ae_all_iff.mpr (fun j ↦ ae_collapse_log_ne hn w hw j)
      filter_upwards [hf, hc] with x hf hc hx p hp
      refine ⟨fun q hq ↦ ?_, fun b hb ↦ ?_⟩
      · have H := hf ![q.1,q.2] ![p.1,p.2] hq.1.2 hp.1.2
          (fun r hr ↦ hq.2 (show (r 0,r 1) ∈ domain from ⟨mem_univ _,hr⟩))
          (fun r hr ↦ hp.2 (show (r 0,r 1) ∈ domain from ⟨mem_univ _,hr⟩))
        exact Prod.ext (congrFun H 0) (congrFun H 1)
      · have ht := (half_tie_envelope (AE5Lomax.expanded w x) b hb).1
        apply lt_of_le_of_ne (le_of_tendsto ht ?_)
        · intro he
          obtain ⟨j,rfl⟩ := critical_is_level w x (card_expanded_pos (by omega) w hw) b hb
          have hsep : x ∈ separated j := fun i hi heq ↦ hi (hx heq)
          apply hc j hsep p hp.1 hp.2
          rw [← log_collapse_expanded w j x hsep, he]
        · filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
          exact hp.2 (show (b,s) ∈ domain from ⟨mem_univ _,hs⟩)

end

end UnivariateML.AE11Slash

end
