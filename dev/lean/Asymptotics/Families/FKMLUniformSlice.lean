module

public import Asymptotics.Families.FKMLUniformFaces
public import Asymptotics.Families.TukeyAliasExpansion
import all Asymptotics.Families.FKMLUniformFaces
import all Asymptotics.Families.TukeyAliasEnvelope
import all UnivariateML.Family.AE4TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Common FKML shape at fixed uniform endpoints

## Deviations

Location is held at truth. The expansion and localization concern the
equal-shape path with scale adjusted to keep both true endpoints fixed.
The boundary comparison gives a sufficient condition for interiority.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {m S s x : ℝ}

def diagonal (m S s : ℝ) : Chart := ((m,S*s),s,s)

theorem diagonal_mem (m : ℝ) (hs : 0 < S) (ha : s ∈ Icc (1 / 2 : ℝ) 1) :
    diagonal m S s ∈ centered m (fun _ ↦ true) := by
  have h : 0 < s := by linarith [ha.1]
  have h' : s ∈ Icc (-1 : ℝ) 1 := ⟨by linarith,ha.2⟩
  exact ⟨⟨mul_pos hs h,h',h'⟩,⟨rfl,trivial⟩,trivial,trivial⟩

theorem diagonal_density (hs : 0 < S) (ha : s ∈ Icc (1 / 2 : ℝ) 1)
    (hu : coord false m S x ∈ Ioo (0 : ℝ) 1) :
    0 < density x (diagonal m S s) ∧
    log (density x (diagonal m S s)) + log (2*S) = Alias.gain (coord false m S x) s := by
  have h : 0 < s := by linarith [ha.1]
  let p := Alias.rank (coord false m S x) s
  obtain ⟨hp,he,_⟩ := Alias.rank_spec hu h
  have hx : physical (diagonal m S s) p = x := by
    change UnivariateML.AE4TukeyLambda.quantileExtended s p = _ at he
    simp only [UnivariateML.AE4TukeyLambda.quantileExtended,ite_eq_right h.ne',
      UnivariateML.LocScaleTukeyLambda.quantile,coord,orient,Bool.false_eq_true,ite_false] at he
    simp [physical,diagonal,tail,h.ne']
    field_simp at he ⊢
    linarith
  have hd := (diagonal_mem m hs ha).1
  rw [← show weight (diagonal m S s) p = density x (diagonal m S s) from
    (density_on hd hp).symm.trans (congrArg (fun t ↦ density t (diagonal m S s)) hx)]
  refine ⟨weight_pos hd hp,?_⟩
  have hp' : 0 < p := hp.1
  have hp'' : 0 < 1-p := sub_pos.mpr hp.2
  have ht : 0 < s * (p ^ (s-1) + (1-p) ^ (s-1)) := by positivity
  simp only [weight,diagonal,Alias.gain,log_inv,mul_assoc]
  rw [log_mul hs.ne' ht.ne',log_mul (by norm_num : (2:ℝ) ≠ 0) hs.ne']
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S)))

private def unitSample (hs : 0 < S) : IIDSample P (uniformLaw 0 1) :=
  let g := coord false m S
  have hm : Measurable g := by
    unfold g coord orient
    simp only [Bool.false_eq_true,ite_false]
    fun_prop
  { obs := fun i ↦ g ∘ y.obs i
    independent := y.independent.comp (fun _ ↦ g) (fun _ ↦ hm)
    law := fun i ↦ (show HasLaw g (uniformLaw 0 1) (Strong.law (param m S)) from
      ⟨hm.aemeasurable,by rw [law_eq m hs]; exact unit_map m hs⟩).comp (y.law i) }

theorem diagonal_expansion (hs : 0 < S) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ s ∈ Icc (1-δ) 1,
      let v := √(n : ℝ) * (1-s)
      Positive y n w (diagonal m S s) ∧
      |gain y S n w (diagonal m S s) -
        Alias.quadratic (normalizedScore y (common m S) n w) v| ≤ ε*v^2 := by
  let X := unitSample y hs
  obtain ⟨δ,hd,hδ,ha⟩ := Alias.expansion X he
  refine ⟨δ,hd,hδ,?_⟩
  filter_upwards [ha,Alias.unit_observations X] with w hw hx
  filter_upwards [hw] with n hn s h
  have hr (i : ℕ) := diagonal_density hs
    (show s ∈ Icc (1 / 2 : ℝ) 1 from ⟨by linarith [h.1],h.2⟩)
    (m:=m) (x:=y.obs i w) (hx i)
  have hp : Positive y n w (diagonal m S s) := fun i ↦ (hr i).1
  have heq : gain y S n w (diagonal m S s) = Alias.total X n w s := by
    rw [gain, Real.log_prod (fun i _ ↦ (hp i).ne'),Alias.total,← Fin.sum_univ_eq_sum_range]
    rw [show (n:ℝ) * log (2*S) = ∑ _i : Fin n, log (2*S) by simp,← Finset.sum_add_distrib]
    exact Finset.sum_congr rfl fun i _ ↦ (hr i).2
  refine ⟨hp,?_⟩
  rw [heq]
  exact hn s h

/-- A competitive diagonal fit has root-n displacement bounded by the
positive part of the score, uniformly over a fixed neighborhood. -/
theorem diagonal_localization (hs : 0 < S) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ s ∈ Icc (1-δ) 1,
      0 ≤ gain y S n w (diagonal m S s) →
      Alias.information * (√(n : ℝ) * (1-s)) ≤
        4 * max (normalizedScore y (common m S) n w) 0 := by
  obtain ⟨δ,hd,hδ,ha⟩ :=
    diagonal_expansion y hs (div_pos Alias.info_pos (by norm_num : (0:ℝ) < 4))
  refine ⟨δ,hd,hδ,?_⟩
  filter_upwards [ha] with w hw
  filter_upwards [hw] with n hn s h hg
  have hq := (abs_le.mp (hn s h).2).2
  unfold Alias.quadratic at hq
  have hv : 0 ≤ √(n : ℝ) * (1-s) := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr h.2)
  rcases hv.eq_or_lt with he|he
  · rw [← he,mul_zero]
    exact mul_nonneg (by norm_num) (le_max_right _ _)
  apply le_trans _ (mul_le_mul_of_nonneg_left (le_max_left _ _) (by norm_num : (0:ℝ) ≤ 4))
  apply le_of_mul_le_mul_right _ he
  linarith

private theorem full_compare {n : ℕ} {w : Ω} {p t : Chart}
    (hp : p ∈ centered m (fun _ ↦ true))
    (hm : IsMaxOn (extendedTotal y logE n w) (centered m (fun _ ↦ true)) p)
    (ht : t ∈ centered m (fun _ ↦ true)) (h : Positive y n w t) :
    Positive y n w p ∧ gain y S n w t ≤ gain y S n w p := by
  have he : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [he,max_log_iff (show centered m (fun _ ↦ true) ⊆ domain from inter_subset_left) hp] at hm
  have hle := isMaxOn_iff.mp hm t ht
  have ht' := Finset.prod_pos (s := Finset.univ) fun i _ ↦ h i
  refine ⟨?_,add_le_add_left (log_le_log ht' hle) _⟩
  intro i
  exact (density_pos_iff hp.1).mpr ((product_pos_iff (fun j : Fin n ↦ y.obs j w)
    hp.1).mp (ht'.trans_le hle) i)

theorem boundary_upper {n : ℕ} {w : Ω} {p : Chart} {q : Bool → ℕ → Ω → Chart}
    (hf : ∀ b, q b n w ∈ single b m ∧
      IsMaxOn (extendedTotal y logE n w) (single b m) (q b n w))
    (hp : p ∈ centered m (fun _ ↦ true)) (h : Positive y n w p)
    (b : Bool) (he : shape b p = 1) :
    2 * gain y S n w p ≤ (profile y q n w).2.2 := by
  have hi : p ∈ single (!b) m := by
    refine ⟨hp.1,hp.2.1,?_⟩
    cases b <;> simpa [shape,mask,allowed] using he
  have hg := (compare_gain y (S:=S) (hf (!b)).1 (hf (!b)).2 hi h).2
  have ht : safe (q (!b) n w) = q (!b) n w := ite_eq_left (hf (!b)).1.1
  have hl := mul_le_mul_of_nonneg_left hg (by norm_num : (0:ℝ) ≤ 2)
  rw [← ht] at hl
  cases b
  · exact le_max_of_le_right hl
  · exact le_max_of_le_left hl

/-- Every bounded local trial gives a simultaneous lower bound on the
full gain and a sufficient test excluding both upper faces. -/
theorem interior_test (hs : 0 < S) {q : Bool → ℕ → Ω → Chart} (hf : BoundaryFits y q)
    {ε : ℝ} (he : 0 < ε) (B : ℝ) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ v ∈ Icc 0 B,
      let lower := Alias.quadratic (normalizedScore y (common m S) n w) v - ε*v^2
      ∀ p ∈ centered m (fun _ ↦ true),
        IsMaxOn (extendedTotal y logE n w) (centered m (fun _ ↦ true)) p →
        lower ≤ gain y S n w p ∧
        ((profile y q n w).2.2 < 2*lower → ∀ b, shape b p < 1) := by
  obtain ⟨δ,hd,hδ,ha⟩ := diagonal_expansion y hs he
  have ht : Tendsto (fun n : ℕ ↦ B / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ha,hf false,hf true] with w hw hl hr
  filter_upwards [hw,hl,hr,ht.eventually (gt_mem_nhds hd),eventually_gt_atTop 0]
    with n hn hL hR hb hn' v hv
  intro lower p hp hm
  have hn0 : 0 < √(n : ℝ) := by positivity
  let a := 1 - v / √(n : ℝ)
  have hu : a ∈ Icc (1-δ) 1 := by
    exact ⟨sub_le_sub_left ((div_le_div_of_nonneg_right hv.2 hn0.le).trans hb.le) _,
      sub_le_self _ (div_nonneg hv.1 hn0.le)⟩
  have hmem := diagonal_mem m hs (show a ∈ Icc (1 / 2 : ℝ) 1 from ⟨by linarith [hu.1],hu.2⟩)
  obtain ⟨hpos,hg⟩ := full_compare y hp hm hmem (hn a hu).1
  have hq := (abs_le.mp (hn a hu).2).1
  rw [show √(n : ℝ) * (1-a) = v by unfold a; field_simp; ring] at hq
  have hlow : lower ≤ gain y S n w p := by unfold lower; linarith
  refine ⟨hlow,?_⟩
  intro hwin b
  have hle : shape b p ≤ 1 := by
    cases b
    · exact hp.1.2.1.2
    · exact hp.1.2.2.2
  exact hle.lt_of_ne fun h ↦ by
    have hbound := boundary_upper y (q:=q) (by rintro (_|_) <;> assumption) hp hpos b h
    linarith

/-- Optimize the fixed-endpoint trials on a convergent subsequence.
The score must pay for the whole boundary gain in this sufficient test. -/
theorem interior_of_score_gap (hs : 0 < S) {q : Bool → ℕ → Ω → Chart}
    (hf : BoundaryFits y q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ z g : ℝ,
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ (profile y q (N j) w).2.2) atTop (𝓝 g) →
      0 < z → g < z^2 / Alias.information →
      ∀ᶠ j in atTop, ∀ p ∈ centered m (fun _ ↦ true),
        IsMaxOn (extendedTotal y logE (N j) w) (centered m (fun _ ↦ true)) p →
        ∀ b, shape b p < 1 := by
  filter_upwards [ae_all_iff.mpr fun k : ℕ ↦
    interior_test y hs hf (one_div_pos.mpr (show 0 < (k:ℝ)+1 by positivity)) k]
    with w hw N hn z g hz hg hpos hgap
  have hi := Alias.info_pos
  let v := z / Alias.information
  have hv : 0 < v := div_pos hpos hi
  have hlim : Tendsto (fun k : ℕ ↦
      2 * (Alias.quadratic z v - 1/((k:ℝ)+1)*v^2)) atTop (𝓝 (z^2 / Alias.information)) := by
    have he : 2 * (Alias.quadratic z v - 0*v^2) = z^2 / Alias.information := by
      unfold Alias.quadratic v
      field_simp
      ring
    rw [← he]
    exact tendsto_const_nhds.mul (tendsto_const_nhds.sub
      (tendsto_one_div_add_atTop_nhds_zero_nat.mul_const _))
  obtain ⟨k,hk,hk'⟩ := ((hlim.eventually (lt_mem_nhds hgap)).and
    (tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop v))).exists
  have ht : Tendsto (fun j ↦ 2 * (Alias.quadratic (normalizedScore y (common m S) (N j) w) v -
      1/((k:ℝ)+1)*v^2)) atTop (𝓝 (2 * (Alias.quadratic z v - 1/((k:ℝ)+1)*v^2))) :=
    tendsto_const_nhds.mul (((hz.const_mul v).sub_const _).sub_const _)
  filter_upwards [hn.eventually (hw k),hg.eventually_lt ht hk] with j hj hwin p hp hm
  exact (hj v ⟨hv.le,hk'⟩ p hp hm).2 hwin

end Asymptotics.FKMLGlobal.Uniform
