module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.LocScaleShiftedGompertz
public import UnivariateML.Family.TiesShiftedGompertz

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-count shifted Gompertz uniqueness

## Deviations

The exact tie is the existing separated-winner theorem, whose outlier
bracket is wider than the source bracket and which does not count all winners.
The stationary comparison does not enumerate a finite stationary list.
Both points are settled later: `CX1ShiftedGompertz.narrow_crossing` gives
exactly two winners in the source bracket, and
`CX1ShiftedGompertz.finite_stationary_comparison` gives a finite candidate list.
-/

@[expose] public section

namespace UnivariateML.AE10ShiftedGompertz

open Set Real Filter MeasureTheory
open scoped Topology
open ShapeFacesShiftedGompertz

noncomputable section

variable {n : ℕ}

private abbrev P := Fin 2 → ℝ

private def physical (p : P) : ℝ × ℝ := (p 0, (p 1)^2)

private def tailTerm (b t : ℝ) := exp (-b * t)

private def factor (b a t : ℝ) := 1 + a * (1 - tailTerm b t)

private theorem factor_pos {b a t : ℝ} (hb : 0 < b) (ha : 0 ≤ a) (ht : 0 ≤ t) :
    0 < factor b a t := by
  have h : tailTerm b t ≤ 1 := exp_le_one_iff.mpr (by nlinarith only [mul_nonneg hb.le ht])
  unfold factor
  linarith only [mul_nonneg ha (sub_nonneg.mpr h)]

private def cell (b a t : ℝ) :=
  log b - b*t - a * tailTerm b t + log (factor b a t)

private def score (b a t : ℝ) :=
  -b + a*b*tailTerm b t + a*b*tailTerm b t / factor b a t

private theorem cell_deriv {b a t : ℝ} (h : factor b a t ≠ 0) :
    HasDerivAt (cell b a) (score b a t) t := by
  have he := ((hasDerivAt_id t).const_mul (-b)).exp
  have hf := ((he.const_sub 1).const_mul a).const_add 1
  convert (((((hasDerivAt_id t).const_mul b).const_sub (log b)).sub
    (he.const_mul a)).add (hf.log h)) using 1
  · funext u
    simp only [cell,tailTerm,factor,Pi.add_apply,Pi.sub_apply,id_eq]
  · simp only [score,factor,tailTerm,id_eq]
    ring

private def U : Set (P × ℝ) := {z | 0 < z.1 0 ∧ 0 < z.2}

private theorem open_U : IsOpen U :=
  (isOpen_lt continuous_const ((continuous_apply 0).comp continuous_fst)).inter
    (isOpen_lt continuous_const continuous_snd)

private theorem regular (z : P × ℝ) (hz : z ∈ U) :
    AnalyticAt ℝ (fun z : P × ℝ ↦ cell (physical z.1).1 (physical z.1).2 z.2) z ∧
      AnalyticAt ℝ (fun z : P × ℝ ↦ score (physical z.1).1 (physical z.1).2 z.2) z := by
  have hb : AnalyticAt ℝ (fun z : P × ℝ ↦ z.1 0) z :=
    ((ContinuousLinearMap.proj 0 : P →L[ℝ] ℝ).analyticAt _).comp analyticAt_fst
  have ha : AnalyticAt ℝ (fun z : P × ℝ ↦ (z.1 1)^2) z :=
    (((ContinuousLinearMap.proj 1 : P →L[ℝ] ℝ).analyticAt _).comp analyticAt_fst).pow 2
  have ht : AnalyticAt ℝ (fun z : P × ℝ ↦ z.2) z := analyticAt_snd
  have he := (hb.neg.mul ht).rexp
  have hf : AnalyticAt ℝ (fun z : P × ℝ ↦ factor (z.1 0) ((z.1 1)^2) z.2) z :=
    (analyticAt_const (v := (1 : ℝ))).add (ha.mul ((analyticAt_const (v := (1 : ℝ))).sub he))
  have hp : 0 < factor (z.1 0) ((z.1 1)^2) z.2 := factor_pos hz.1 (sq_nonneg _) hz.2.le
  refine ⟨?_, ?_⟩
  · have hlog := (analyticAt_log hp).comp (g := log) (x := z) hf
    have hbLog := (analyticAt_log hz.1).comp (g := log) (x := z) hb
    exact ((hbLog.sub (hb.mul ht)).sub (ha.mul he)).add hlog
  · exact (hb.neg.add ((ha.mul hb).mul he)).add (((ha.mul hb).mul he).div hf hp.ne')

private theorem score_limit {b a : ℝ} (hb : 0 < b) (ha : 0 ≤ a) :
    Tendsto (score b a) atTop (𝓝 (-b)) := by
  have he : Tendsto (tailTerm b) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos hb))
  have hf : Tendsto (factor b a) atTop (𝓝 (1 + a)) := by
    change Tendsto (fun t ↦ 1+a*(1-tailTerm b t)) atTop (𝓝 (1+a))
    simpa only [sub_zero,mul_one] using ((he.const_sub 1).const_mul a).const_add 1
  have hm : Tendsto (fun t ↦ a*b*tailTerm b t) atTop (𝓝 0) := by
    simpa using he.const_mul (a*b)
  have hz : 1+a ≠ 0 := by linarith
  have hcont : ContinuousAt (fun u : ℝ × ℝ ↦ -b+u.1+u.1/u.2) (0,1+a) := by
    fun_prop (disch := exact hz)
  change Tendsto (fun t ↦ -b+a*b*tailTerm b t+a*b*tailTerm b t/factor b a t)
    atTop (𝓝 (-b))
  simpa only [Function.comp_def, Function.prod_apply, zero_div, add_zero] using
    hcont.tendsto.comp (hm.prodMk_nhds hf)

private theorem identify (p q : P) (hp : 0 < p 0) (hq : 0 < q 0)
    (h : ∀ t > 0, score (p 0) ((p 1)^2) t = score (q 0) ((q 1)^2) t) :
    physical p = physical q := by
  have htail : score (p 0) ((p 1)^2) =ᶠ[atTop] score (q 0) ((q 1)^2) :=
    (eventually_gt_atTop (0 : ℝ)).mono fun t ht ↦ h t ht
  have hb := tendsto_nhds_unique_of_eventuallyEq (score_limit hp (sq_nonneg _))
    (score_limit hq (sq_nonneg _)) htail
  have hrate : p 0 = q 0 := neg_injective hb
  have at_zero (b a : ℝ) : Tendsto (score b a) (𝓝[>] (0 : ℝ)) (𝓝 (-b + 2*a*b)) := by
    have he : Continuous (tailTerm b) := by unfold tailTerm; fun_prop
    have hf : Continuous (factor b a) := by unfold factor; fun_prop
    have hm : Continuous (fun t ↦ a*b*tailTerm b t) := by fun_prop
    have h₀ : factor b a 0 ≠ 0 := by simp [factor, tailTerm]
    have hc : ContinuousAt (score b a) 0 :=
      (hm.continuousAt.const_add (-b)).add (hm.continuousAt.div hf.continuousAt h₀)
    have heq : score b a 0 = -b + 2*a*b := by simp [score, factor, tailTerm]; ring
    rw [← heq]
    exact hc.tendsto.mono_left nhdsWithin_le_nhds
  have hlocal : score (p 0) ((p 1)^2) =ᶠ[𝓝[>] (0 : ℝ)] score (q 0) ((q 1)^2) := by
    have hmem : ∀ᶠ t in 𝓝[>] (0 : ℝ), t ∈ Ioi (0 : ℝ) := self_mem_nhdsWithin
    exact hmem.mono fun t ht ↦ h t ht
  have heq := tendsto_nhds_unique_of_eventuallyEq (at_zero (p 0) ((p 1)^2))
    (at_zero (q 0) ((q 1)^2)) hlocal
  rw [← hrate] at heq
  refine Prod.ext hrate (mul_left_cancel₀ hp.ne' ?_)
  change p 0 * (p 1)^2 = p 0 * (q 1)^2
  nlinarith only [heq]

/-- Expand the positive level counts and append the fixed count at zero. -/
def sample (w : Fin n → ℕ) (x : Fin n → ℝ) (k : ℕ) :
    Fin (Fintype.card (Σ i, Fin (w i)) + k) → ℝ :=
  Fin.addCases (AE5Lomax.expanded w x) (fun _ ↦ 0)

private theorem sample_sum (w : Fin n → ℕ) (x : Fin n → ℝ) (k : ℕ) (f : ℝ → ℝ) :
    (∑ j, f (sample w x k j)) = (∑ i, (w i : ℝ) * f (x i)) + k * f 0 := by
  rw [Fin.sum_univ_add]
  simp [sample, AE6Counts.sum_expanded, nsmul_eq_mul]

private theorem logLik_eq_sum {N : ℕ} (x : Fin N → ℝ) (b a : ℝ) :
    logLik x b a = ∑ j, cell b a (x j) := by
  simp [cell, factor, tailTerm, logLik, survivalSum, Finset.sum_add_distrib,
    Finset.sum_sub_distrib, ← Finset.mul_sum, nsmul_eq_mul]

/-- Five or more variable positive levels, with arbitrary positive counts
and an arbitrary fixed zero count, give a singleton almost everywhere
on the corresponding level space. The physical log likelihood attains
on every nonconstant nonnegative expanded sample. -/
theorem all_free (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (Function.Injective x) →
      ∃! p, p ∈ jointDomain ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ logLik (sample w x k) q.1 q.2) jointDomain p) ∧
    (∀ x : Fin n → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ jointDomain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik (sample w x k) q.1 q.2)
        jointDomain p) ↔ ∃ i j, sample w x k i ≠ sample w x k j)) ∧
    (∃ m ∈ Ioo (81 / 10 : ℝ) 128,
      let y : Fin 10 → ℝ := fun i ↦ if i = 0 then m else 1
      let L := fun p : ℝ × ℝ ↦ logLik y p.1 p.2
      let p₀ := (exponentialRate y, 0)
      p₀ ∈ jointDomain ∧ IsMaxOn L jointDomain p₀ ∧
        ∃ b > (117 / 200 : ℝ), ∃ a > (0 : ℝ),
          (b,a) ∈ jointDomain ∧ IsMaxOn L jointDomain (b,a)) := by
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
    have := AE6Counts.expanded_card_pos hw hn
    omega
  have hs (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) : ∀ i, 0 ≤ sample w x k i := by
    intro i
    refine Fin.addCases (fun j ↦ ?_) (fun j ↦ ?_) i
    · simpa [sample, AE5Lomax.expanded] using hx ((Fintype.equivFin _).symm j).1
    · simp [sample]
  refine ⟨?_, (fun x hx ↦ LocScaleShiftedGompertz.joint_criterion hN _ (hs x hx)),
    TiesShiftedGompertz.exponential_positive_shape_tie⟩
  intro hlevels
  let f (z : P × ℝ) := cell (physical z.1).1 (physical z.1).2 z.2
  let d (z : P × ℝ) := score (physical z.1).1 (physical z.1).2 z.2
  let W := ∑ i, (w i : ℝ)
  have hW : 0 < W := Finset.sum_pos' (fun i _ ↦ Nat.cast_nonneg (w i))
    ⟨⟨0, by omega⟩, Finset.mem_univ _, by exact_mod_cast hw ⟨0, by omega⟩⟩
  let c (p : P) := k * (log (p 0) - (p 1)^2) / W
  have hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U := by
    have hb := (continuous_apply (0 : Fin 2)).comp
      (continuous_fst : Continuous (Prod.fst : P × ℝ → P))
    have ha := (continuous_apply (1 : Fin 2)).comp
      (continuous_fst : Continuous (Prod.fst : P × ℝ → P))
    have hlog : ContinuousOn (fun z : P × ℝ ↦ log (z.1 0)) U :=
      hb.continuousOn.log (fun z (hz : z ∈ U) ↦ (show 0 < z.1 0 from hz.1).ne')
    exact (continuousOn_const.mul (hlog.sub (ha.continuousOn.pow 2))).div_const _
  have hsep (p q : P) (hne : physical p ≠ physical q)
      (hex : ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U) :
      ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U ∧ d (p,t) ≠ d (q,t) := by
    obtain ⟨t, hp, hq⟩ := hex
    by_contra! hh
    exact hne (identify p q hp.1 hq.1 fun u hu ↦ hh u ⟨hp.1, hu⟩ ⟨hq.1, hu⟩)
  have hconn (p q : P) : IsPreconnected {t | (p,t) ∈ U ∧ (q,t) ∈ U} := by
    by_cases h : 0 < p 0 ∧ 0 < q 0
    · convert (convex_Ioi (0 : ℝ)).isPreconnected using 1
      ext t
      simp [U, h.1, h.2]
    · convert isPreconnected_empty using 1
      ext t
      simp only [mem_ofPred_eq, U, mem_empty_iff_false, iff_false]
      exact fun ht ↦ h ⟨ht.1.1, ht.2.1⟩
  have hae := AE3WeightedChart.ae_unique_class_of_analytic_score (by omega : 2 + 2 < n)
    open_U (f := f) (d := d) (c := c) (fun z hz ↦ (regular z hz).1.continuousAt.continuousWithinAt)
    (fun z hz ↦ (regular z hz).2) hc
    (fun p t ht ↦ cell_deriv (factor_pos ht.1 (sq_nonneg _) ht.2.le).ne')
    hconn physical hsep w hw
  have eq (p : P) (x : Fin n → ℝ) :
      AE3WeightedChart.likelihood f c w p x =
        logLik (sample w x k) (physical p).1 (physical p).2 := by
    rw [logLik_eq_sum, sample_sum]
    change (∑ i, (w i : ℝ) * (c p + f (p,x i))) = (∑ i, (w i : ℝ) * f (p,x i)) + _
    simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
    have hz : cell (physical p).1 (physical p).2 0 = log (p 0) - (p 1)^2 := by
      simp [cell,tailTerm,factor,physical]
    rw [hz]
    change W * (k * (log (p 0) - (p 1)^2) / W) + _ = _ + _
    rw [mul_div_cancel₀ _ hW.ne',add_comm]
  filter_upwards [hae] with x hx hxpos hinj
  apply (AE6Counts.existsUnique_iff_exists ?_).mpr
  · apply (LocScaleShiftedGompertz.joint_criterion hN _ (hs x fun i ↦ (hxpos i).le)).mpr
    have hne : ∃ i j, AE5Lomax.expanded w x i ≠ AE5Lomax.expanded w x j :=
      (AE6Counts.nonconstant_expanded_iff hw x).mpr
        ⟨⟨0, by omega⟩, ⟨1, by omega⟩, fun h ↦ by have := hinj h; simp at this⟩
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨Fin.castAdd k i, Fin.castAdd k j, by simpa [sample] using hij⟩
  · intro u v hu hv
    have lift (r : ℝ × ℝ) (hr : r ∈ jointDomain ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ logLik (sample w x k) q.1 q.2) jointDomain r) :
        ∃ p : P, physical p = r ∧ UniqueAE.Winner (AE3WeightedChart.domain U)
          (AE3WeightedChart.likelihood f c w) x p := by
      let p : P := ![r.1, sqrt r.2]
      have hr₁ : 0 < r.1 := hr.1.1
      have hr₂ : 0 ≤ r.2 := hr.1.2
      have hp : physical p = r := by simp [physical, p, sq_sqrt hr₂]
      refine ⟨p, hp, fun i ↦ ⟨hr₁, hxpos i⟩, fun q hq ↦ ?_⟩
      rw [eq, eq, hp]
      exact hr.2 ⟨(hq ⟨0, by omega⟩).1, sq_nonneg _⟩
    obtain ⟨p, rfl, hp⟩ := lift u hu
    obtain ⟨q, rfl, hq⟩ := lift v hv
    exact hx p q hp hq

/-- For a nonconstant nonnegative sample, the global maximizing set is
obtained by comparing the optimized exponential height and all interior
stationary heights. -/
theorem stationary_comparison (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (hne : ∃ i j, x i ≠ x j) (p : ℝ × ℝ) :
    let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
    let C : Set (ℝ × ℝ) :=
      {q | q = (exponentialRate x,0) ∧ (n : ℝ) ≤ 2 * survivalSum x (exponentialRate x)} ∪
      {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0}
    (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔ p ∈ C ∧ IsMaxOn L C p := by
  intro L C
  obtain ⟨i,j,hij⟩ := hne
  have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
  have hS : 0 < ∑ i, x i := by
    by_cases hi : 0 < x i
    · exact Finset.sum_pos' (fun k _ ↦ hx k) ⟨i,Finset.mem_univ _,hi⟩
    · have hj : 0 < x j := lt_of_le_of_ne (hx j)
        (fun h ↦ hij ((le_antisymm (le_of_not_gt hi) (hx i)).trans h))
      exact Finset.sum_pos' (fun k _ ↦ hx k) ⟨j,Finset.mem_univ _,hj⟩
  have hb₀ : 0 < exponentialRate x := div_pos (by exact_mod_cast hn) hS
  have h₀ : (exponentialRate x,0) ∈ jointDomain := ⟨hb₀,le_rfl⟩
  have hsub : C ⊆ jointDomain := by
    rintro q (hq | hq)
    · exact hq.1.symm ▸ h₀
    · exact ⟨hq.1,hq.2.1.le⟩
  have hstationary (q : ℝ × ℝ) (hq : q ∈ jointDomain) (hm : IsMaxOn L jointDomain q) :
      q ∈ C := by
    have hb : 0 < q.1 := hq.1
    rcases (show 0 ≤ q.2 from hq.2).eq_or_lt with h | h
    · have hre : q.1 = exponentialRate x := by
        by_contra he
        have hh := exponential_strict hn hS hb he
        have hqle := hm h₀
        change logLik x (exponentialRate x) 0 ≤ logLik x q.1 q.2 at hqle
        rw [← h] at hqle
        exact hh.not_ge hqle
      have hp0 : q = (exponentialRate x,0) := Prod.ext hre h.symm
      obtain ⟨a,ha,ham,hu,he⟩ := held_rate_unique hn hx hb₀
      have hz : IsMaxOn (logLik x (exponentialRate x)) (Ici 0) 0 := by
        intro t ht
        have hh := hm (show (exponentialRate x,t) ∈ jointDomain from ⟨hb₀,ht⟩)
        change logLik x (exponentialRate x) t ≤ logLik x q.1 q.2 at hh
        simpa [hre,← h] using hh
      exact Or.inl ⟨hp0,he.mp (hu 0 le_rfl hz).symm⟩
    · have hlocal : jointDomain ∈ 𝓝 q := by
        have hopen : IsOpen (Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)) := isOpen_Ioi.prod isOpen_Ioi
        exact mem_of_superset (hopen.mem_nhds ⟨hb,h⟩) (fun _ hp ↦ ⟨hp.1,hp.2.le⟩)
      exact Or.inr ⟨hb,h,(hm.isLocalMax hlocal).fderiv_eq_zero⟩
  constructor
  · rintro ⟨hp,hm⟩
    exact ⟨hstationary p hp hm, fun q hq ↦ hm (hsub hq)⟩
  · rintro ⟨hp,hm⟩
    obtain ⟨q,hq,hqmax⟩ := joint_attains hn hx ⟨i,j,hij⟩
    have hqC := hstationary q hq hqmax
    exact ⟨hsub hp,fun r hr ↦ (hqmax hr).trans (hm hqC)⟩

/-- Every nonempty constant nonnegative sample has unbounded log likelihood,
including a sample consisting entirely of zeros. -/
theorem constant_unbounded (hn : 0 < n) {v : ℝ} (hv : 0 ≤ v) :
    ¬ BddAbove ((fun q : ℝ × ℝ ↦ logLik (fun _ : Fin n ↦ v) q.1 q.2) '' jointDomain) := by
  rintro ⟨t,ht⟩
  have h := (joint_constant_unbounded hn v hv).eventually_gt_atTop t
  obtain ⟨b,hb,hv'⟩ := ((eventually_gt_atTop (0 : ℝ)).and h).exists
  exact hv'.not_ge (ht ⟨(b,exp (b*v)),⟨hb,(exp_pos _).le⟩,rfl⟩)

end

end UnivariateML.AE10ShiftedGompertz

end
