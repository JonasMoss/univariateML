module

public import Asymptotics.Families.GandhSkewModel
public import Asymptotics.Confine.Strong
public import Asymptotics.Basic.StrongCriterion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact exclusion for the complete Tukey model

On compact fitting sets the density has a uniform ceiling. A finite
cover of truncated log ratio comparisons therefore excludes every
compact set missing the true parameter, almost surely eventually.
All comparisons go back to the product, including zero likelihood.

## Deviations

The compact set need not keep any coordinate fixed. Separate tail
bounds are needed to pass from compact sets to a noncompact domain.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory UnivariateML GQuantile
open Asymptotics.GandhTail
open scoped ENNReal Matrix

namespace Asymptotics.GandhSkew

noncomputable section

variable {n : ℕ} {x : ℝ}

variable {p q : P4} {K : Set P4}

def likelihood (n : ℕ) (x : Fin n → ℝ) (p : P4) := ∏ i, f (x i) p

theorem prod_pos {x : Fin n → ℝ} (hp : ∀ i, 0 < f (x i) p) :
    0 < likelihood n x p := Finset.prod_pos fun i _ ↦ hp i

theorem feasible {x : Fin n → ℝ} (hp : 0 < likelihood n x p) (i : Fin n) :
    0 < f (x i) p := all_pos (g := p.2) (p := p.1) x hp i

theorem compare {x : Fin n → ℝ} (hp : ∀ i, 0 < f (x i) p)
    (h : likelihood n x p ≤ likelihood n x q) : 0 ≤ ∑ i, trunc p (x i) q := by
  have hq := feasible ((prod_pos hp).trans_le h)
  have hi := log_le_log (prod_pos hp) h
  rw [likelihood,likelihood,Real.log_prod (fun i _ ↦ (hp i).ne'),
    Real.log_prod (fun i _ ↦ (hq i).ne')] at hi
  have hb : 0 ≤ ∑ i, (log (f (x i) q) - log (f (x i) p)) := by
    rw [Finset.sum_sub_distrib]
    exact sub_nonneg.mpr hi
  refine hb.trans (Finset.sum_le_sum fun i _ ↦ ?_)
  rw [trunc,ratio4,ite_eq_left (hp i),← log_div (hq i).ne' (hp i).ne']
  exact log_le_log (div_pos (hq i) (hp i)) (le_max_right _ _)

theorem ceiling (hc : IsCompact K) (hs : K ⊆ domain) :
    ∃ C : ℝ, ∀ x, ∀ q ∈ K, f x q ≤ exp C := by
  rcases K.eq_empty_or_nonempty with rfl|hn
  · exact ⟨0,by simp⟩
  obtain ⟨a,ha,hm⟩ := hc.exists_isMinOn hn (f := fun p ↦ p.1.1.2) (by fun_prop)
  obtain ⟨b,_,hb⟩ := hc.exists_isMaxOn hn (f := fun p ↦ |p.2|) (by fun_prop)
  refine ⟨-log a.1.1.2 + (|b.2|+1)^2/2,fun x q hq ↦ ?_⟩
  have hp : q.1 ∈ D := hs hq
  have h₁ : 0 < a.1.1.2 := (hs ha).1
  have h₂ : (|q.2|+1)^2 ≤ (|b.2|+1)^2 := by
    have h₃ : |q.2| ≤ |b.2| := hb hq
    gcongr
  by_cases hx : x ∈ range (Q q.2 q.1)
  · obtain ⟨z,rfl⟩ := hx
    rw [f,pdf_eq hp,exp_le_exp]
    linarith [UnivariateML.GandhTail.score_scale hp.1 hp.2 h₁ (hm hq) q.2 z,abs_nonneg z]
  exact (le_of_not_gt ((pos_iff _ _ _).not.mpr hx)).trans (exp_pos _).le

theorem cont_trunc (x : ℝ) (p : P4) : ContinuousOn (trunc p x) domain := by
  have hf : ContinuousOn (f x) domain :=
    joint.comp (f := fun q ↦ (x,q)) (by fun_prop) (fun q h ↦ ⟨trivial,h⟩)
  have hr : ContinuousOn (ratio4 p x) domain := by
    unfold ratio4
    split_ifs
    · exact hf.div_const _
    · exact continuousOn_const
  exact (continuousOn_const (c := exp (-2)) |>.sup hr).log
    (fun _ _ ↦ (lt_max_of_lt_left (exp_pos _)).ne')

theorem separate (hp : p ∈ domain) (hc : IsCompact K) (hs : K ⊆ domain)
    (hq : q ∈ K) (hn : q ≠ p) :
    ∃ U : Set P4, ∃ u : ℝ → ℝ, IsOpen U ∧ q ∈ U ∧ Measurable u ∧ Integrable u (ν p) ∧
      (∀ᵐ x ∂ν p, ∀ r ∈ K ∩ U, trunc p x r ≤ u x) ∧ (∫ x, u x ∂ν p) < 0 := by
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  have hm : ∀ r ∈ K, Measurable (fun x ↦ trunc p x r) :=
    fun _ hr ↦ (measurable_const.max (measurable_ratio4 hp (hs hr))).log
  have ht (x) := (cont_trunc x p).mono hs
  obtain ⟨C,hC⟩ := ceiling hc hs
  let v x := max (-2) (C - log (f x p))
  have hi : Integrable v (ν p) :=
    (integrable_const (-2:ℝ)).sup ((integrable_const C).sub (entropy (p := p.1) hp p.2))
  have hu : ∀ᵐ x ∂ν p, ∀ r ∈ K, trunc p x r ≤ v x := by
    filter_upwards [pos_ae (p := p.1) hp p.2] with x hx
    intro r hr
    change 0 < f x p at hx
    rw [trunc,ratio4,ite_eq_left hx,log_le_iff_le_exp (lt_max_of_lt_left (exp_pos _))]
    refine max_le (exp_le_exp.mpr (le_max_left _ _)) ?_
    refine le_trans ?_ (exp_le_exp.mpr (le_max_right _ _))
    rw [exp_sub,exp_log hx]
    exact div_le_div_of_nonneg_right (hC x r hr) hx.le
  obtain ⟨w,hw,hw',hb,hg⟩ := strict hp (hs hq) hn
  change ∃ U : Set P4, ∃ u : ℝ → ℝ, IsOpen U ∧ q ∈ U ∧ Measurable u ∧ Integrable u (ν p) ∧
    (∀ᵐ x ∂ν p, ∀ r ∈ K ∩ id ⁻¹' U, trunc p x r ≤ u x) ∧ (∫ x, u x ∂ν p) < 0
  apply exists_integrable_neighborhood_envelope hm ht hw hw' hi hu _ hg
  refine ae_of_all _ fun x ε hε ↦ ?_
  have he := (ht x q hq).eventually (gt_mem_nhds
    (show trunc p x q < w x + ε by linarith [hb x]))
  obtain ⟨W,hW,hw⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp he
  exact ⟨W,hW,fun _ hr ↦ le_of_lt (hw ⟨hr.2,hr.1⟩)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem ordinary (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    ∀ᵐ ω ∂P, ∀ i, 0 < f (s.obs i ω) p ∧ s.obs i ω ≠ p.1.1.1 := by
  have hx : ∀ᵐ x ∂ν p, x ≠ p.1.1.1 := by
    simpa [ae_iff,ν] using atomless (p := p.1) hp p.2 p.1.1.1
  have ht : ∀ᵐ x ∂ν p, 0 < f x p := pos_ae (p := p.1) hp p.2
  apply ae_all_iff.mpr
  intro i
  have he := ht.and hx
  rw [← (s.law i).map_eq] at he
  exact ae_of_ae_map (s.law i).aemeasurable he

theorem compact (hp : p ∈ domain) (s : IIDSample P (ν p))
    (hc : IsCompact K) (hs : K ⊆ domain) (hn : p ∉ K) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ K,
      likelihood n (StrongCriterion.data s n ω) q <
        likelihood n (StrongCriterion.data s n ω) p := by
  classical
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  have ha (z : K) := separate hp hc hs z.prop (fun h ↦ hn (h ▸ z.prop))
  choose W u hW hz hm hi hb hg using ha
  obtain ⟨F,hF⟩ := hc.elim_finite_subcover W hW
    (fun z h ↦ mem_iUnion.mpr ⟨⟨z,h⟩,hz _⟩)
  have he : (fun x ↦ trunc p x p) = fun _ ↦ 0 := by
    funext x
    have hr : ratio4 p x p = 1 := by
      unfold ratio4
      split
      · exact div_self (by positivity)
      · rfl
    rw [trunc,hr,max_eq_right (exp_le_one_iff.mpr (by norm_num)),log_one]
  obtain ⟨δ,hδ,hex⟩ := StrongExcludes.excludes_finite (P := P)
    (C := meanGap s (trunc p) p) F (fun i ↦ K ∩ W i)
    (fun i _ ↦ StrongExcludes.excludes_of_envelope s (by rw [he]; exact measurable_const)
      (by rw [he]; exact integrable_const _) (hm i) (hi i) (hb i)
      (by rw [he,integral_zero]; exact hg i))
  filter_upwards [hex,ordinary hp s] with ω hω hobs
  filter_upwards [hω] with n hn q hq
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hq)
  obtain ⟨hf,hv⟩ := mem_iUnion.mp hi
  have hneg := hδ.trans (hn q (mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hf,hq,hv⟩⟩))
  rw [meanGap,he] at hneg
  simp only [empiricalMean,Finset.sum_const_zero,mul_zero,zero_sub,neg_pos,smul_eq_mul] at hneg
  by_contra! hbad
  apply hneg.not_ge
  apply mul_nonneg (by positivity)
  rw [← Fin.sum_univ_eq_sum_range]
  exact compare (fun i ↦ (hobs i).1) hbad

end
end Asymptotics.GandhSkew
end
