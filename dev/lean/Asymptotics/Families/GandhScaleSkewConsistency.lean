module

public import Asymptotics.Families.GandhScaleSkewWindow
public import Asymptotics.Families.GandhSkewWindows
import all Asymptotics.Families.GandhTailConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global consistency with free scale and skew in the Tukey model

A fixed positive fraction of observations on the favorable side pays
for every possible spike on the opposite side. An integrable logarithmic
bound near the held median controls the remaining terms. Compact
separation and selection then apply to the exact product likelihood.

## Deviations

The median and a strictly positive tail h are held at truth. The
measurable selector maximizes eventually almost surely. No rate or
limiting distribution is asserted.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

open MeasureTheory ProbabilityTheory Asymptotics.GandhSkew

variable {p : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def allowed (p : P4) : Set P4 :=
  {q | q.1.1.1 = p.1.1.1 ∧ 0 < q.1.1.2 ∧ q.1.2 = p.1.2}

theorem subdomain (hp : p ∈ domain) : allowed p ⊆ domain := by
  intro q hq
  exact ⟨hq.2.1, hq.2.2.symm ▸ (show 0 ≤ p.1.2 from hp.2)⟩

def burden (p : P4) (x : ℝ) :=
  envelope p.1.2 p.1.1.1 x - p.1.2 * log (f x p)

theorem burden_bound (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    ∃ B : ℝ, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, empiricalMean s (burden p) n ω < B := by
  have hi : Integrable (burden p) (ν p) :=
    ((GandhTail.integrable_dip (p := p.1) hp p.2 p.1.1.1).const_mul
      (p.1.2 + 3/4)).sub ((GandhTail.entropy (p := p.1) hp p.2).const_mul p.1.2)
  have hm : Measurable (burden p) := by
    have hm' : Measurable (nearMedian p.1.1.1) :=
      ((measurable_log.comp (measurable_id.sub_const p.1.1.1)).norm).indicator measurableSet_Icc
    exact (hm'.const_mul _).sub
      ((GandhTail.cont_x (p := p.1) hp p.2).measurable.log.const_mul _)
  obtain ⟨B, hB⟩ := exists_gt (∫ x, burden p x ∂ν p)
  refine ⟨B, ?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
  exact hω.eventually (gt_mem_nhds hB)

theorem emp_eq {s : IIDSample P (ν p)} {n : ℕ} (hn : 0 < n) (ω : Ω) (g : ℝ → ℝ) :
    (n:ℝ) * empiricalMean s g n ω = ∑ i, g (StrongCriterion.data s n ω i) := by
  have hn' : (0 : ℝ) < n := by positivity
  rw [empiricalMean, smul_eq_mul, mul_inv_cancel_left₀ hn'.ne']
  exact (Fin.sum_univ_eq_sum_range (fun i ↦ g (s.obs i ω)) n).symm

theorem competitive {x : Fin n → ℝ} (hh : 0 < p.1.2) (hs : 0 < σ)
    (hp : ∀ i, 0 < f (x i) p)
    (hL : likelihood n x p ≤ likelihood n x (((p.1.1.1, σ), p.1.2), v))
    {B : ℝ} (hb : ∑ i, burden p (x i) < n * B) :
    Competitive p.1.2 p.1.1.1 B x v σ := by
  have he := log_le_log (prod_pos hp) hL
  rw [log_product hh hs, log_exp, likelihood, Real.log_prod (fun i _ ↦ (hp i).ne')] at he
  simp only [burden, Finset.sum_sub_distrib, ← Finset.mul_sum] at hb
  simp only [Competitive, margin, Finset.sum_sub_distrib, ← Finset.mul_sum]
  unfold total at he
  linarith [mul_le_mul_of_nonneg_left he hh.le]

theorem tight (hp : p ∈ domain) (hh : 0 < p.1.2) (s : IIDSample P (ν p)) :
    ∃ G l u : ℝ, 0 < l ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ allowed p,
      likelihood n (StrongCriterion.data s n ω) p ≤ likelihood n (StrongCriterion.data s n ω) q →
      |q.2| ≤ G ∧ q.1.1.2 ∈ Icc l u := by
  obtain ⟨D, a, hD, ha, M, N, hM, hN, hside⟩ := sides hp s
  obtain ⟨d, hd, hw⟩ := windows hp s (half_pos ha)
  obtain ⟨B, hB⟩ := burden_bound hp s
  let G := bound B p.1.2 d a
  refine ⟨G, exp ((-B - shiftCost p.1.2 G) * (4/3)), exp ((G+1)^2/2 + B/p.1.2),
    exp_pos _, ?_⟩
  filter_upwards [ordinary hp s, hside, hw, hB] with ω ho ha' hw' hB'
  filter_upwards [ha', hw', hB', eventually_gt_atTop 0] with n hm he hb hn q hq hL
  rcases q with ⟨⟨⟨m, σ⟩, k⟩, v⟩
  change m = p.1.1.1 ∧ 0 < σ ∧ k = p.1.2 at hq
  obtain ⟨hm', hs, hk⟩ := hq
  subst m k
  let x := StrongCriterion.data s n ω
  have hn' : (0 : ℝ) < n := by positivity
  have hx (i : Fin n) : x i ≠ p.1.1.1 := (ho i).2
  have hc : Competitive p.1.2 p.1.1.1 B x v σ := by
    refine competitive (x := x) hh hs (fun i ↦ (ho i).1) hL ?_
    unfold x
    rw [← emp_eq hn]
    exact mul_lt_mul_of_pos_left hb hn'
  have hv : |v| ≤ G := by
    by_cases hz : v = 0
    · rw [hz, abs_zero]
      exact zero_le_one.trans (le_max_left _ _)
    obtain ⟨E, hE, hE'⟩ := he (p.1.1.1 - σ / v)
    obtain ⟨U, hU, hU'⟩ : ∃ U : Set ℝ, (∀ y ∈ U, 0 < v * (y - p.1.1.1)) ∧
        a ≤ empiricalMean s (mark U) n ω := by
      rcases lt_or_gt_of_ne hz with hv|hv
      · exact ⟨M, fun y hy ↦ mul_pos_of_neg_of_neg hv
          ((hM y hy).trans_lt (neg_neg_of_pos hD)), hm.1⟩
      exact ⟨N, fun y hy ↦ mul_pos hv (hD.trans_le (hN y hy)), hm.2⟩
    refine hc.skew hn hh ha hd hs hx hU hE' ?_ ?_
    · unfold x
      rw [← emp_eq hn]
      exact mul_le_mul_of_nonneg_left hU' hn'.le
    unfold x
    rw [← emp_eq hn]
    exact mul_lt_mul_of_pos_left hE hn'
  exact ⟨hv, hc.scale hn hh hv hs hx⟩

variable [IsProbabilityMeasure P]

theorem exclusion (hp : p ∈ domain) (hh : 0 < p.1.2) (s : IIDSample P (ν p)) :
    StrongCriterion.Exclusion s likelihood (allowed p) p := by
  obtain ⟨G, l, u, hl, ht⟩ := tight hp hh s
  intro ε hε
  let B : Set P4 := ((({p.1.1.1} : Set ℝ) ×ˢ Icc l u) ×ˢ {p.1.2}) ×ˢ Icc (-G) G
  have hc : IsCompact B :=
    ((isCompact_singleton.prod isCompact_Icc).prod isCompact_singleton).prod isCompact_Icc
  have hd : B ⊆ domain := by
    intro q hq
    have he : q.1.2 = p.1.2 := hq.1.2
    exact ⟨hl.trans_le hq.1.1.2.1, by rw [he]; exact hh.le⟩
  let K := B ∩ {q | ε ≤ dist q p}
  have hk : IsCompact K := hc.inter_right (isClosed_le continuous_const
    (continuous_id.dist continuous_const))
  have hn : p ∉ K := by
    intro he
    have h : ε ≤ dist p p := he.2
    rw [dist_self] at h
    exact hε.not_ge h
  filter_upwards [ht, compact hp s hk (inter_subset_left.trans hd) hn] with ω h₁ h₂
  filter_upwards [h₁, h₂] with n h₁ h₂ q hq he
  by_contra! hL
  obtain ⟨hv, hs⟩ := h₁ q hq hL
  exact (h₂ q ⟨⟨⟨⟨hq.1, hs⟩, hq.2.2⟩, abs_le.mp hv⟩, he⟩).not_ge hL

def scales : Set P4 := {q | 0 < q.1.1.2}
def holds (p : P4) : Set P4 := {q | q.1.1.1 = p.1.1.1 ∧ q.1.2 = p.1.2}

theorem allowed_eq (p : P4) : scales ∩ holds p = allowed p := by
  ext q
  simp only [scales, holds, allowed, mem_inter_iff, mem_ofPred_eq]
  tauto

theorem model (hp : p ∈ domain) : StrongCriterion.Model scales (holds p) likelihood := by
  have hc : IsClosed (holds p) :=
    (isClosed_eq (by fun_prop : Continuous (fun q : P4 ↦ q.1.1.1)) continuous_const).inter
      (isClosed_eq (by fun_prop) continuous_const)
  refine ⟨isOpen_lt continuous_const (by fun_prop), hc, ?_⟩
  intro n
  rw [allowed_eq]
  apply continuousOn_finsetProd
  intro i _
  exact joint.comp (f := fun z : (Fin n → ℝ) × P4 ↦ (z.1 i, z.2))
    (by fun_prop) fun _ hz ↦ ⟨trivial, subdomain hp hz.2⟩

theorem consistent (hp : p ∈ domain) (hh : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4) (hm : StrongCriterion.Maximizes s likelihood (allowed p) m) :
    Consistent P m.estimate p := by
  have he := exclusion hp hh s
  rw [← allowed_eq] at hm he
  exact StrongCriterion.consistent (model hp) ⟨hp.1, rfl, rfl⟩ s he m hm

theorem selection (hp : p ∈ domain) (hh : 0 < p.1.2) (s : IIDSample P (ν p)) :
    ∃ m : EstimatorSequence Ω P4,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ allowed p ∧
        IsMaxOn (likelihood n (StrongCriterion.data s n ω)) (allowed p) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      StrongCriterion.Maximizes s likelihood (allowed p) m ∧ Consistent P m.estimate p := by
  have he := exclusion hp hh s
  rw [← allowed_eq] at he
  simpa only [allowed_eq] using StrongCriterion.selection (model hp)
    (p := p) ⟨hp.1, rfl, rfl⟩ s he

end
end Asymptotics.GandhScaleSkew
end
