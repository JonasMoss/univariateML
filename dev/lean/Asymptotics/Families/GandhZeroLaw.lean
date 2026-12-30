module

public import Asymptotics.Families.GandhZeroTaylor
public import Asymptotics.Basic.Empirical
public import Asymptotics.Local.Law

/-!
# Laws of large numbers for the one-sided Taylor bounds

Four fixed sample averages suffice for all local competitors and trials.
In particular, the bound used for support clearance is independent of
the desired accuracy of the quadratic approximation.

## Deviations

The event uses the fixed true distribution. It does not imply uniformity
over the shapes.
-/

@[expose] public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GandhZeroModel Asymptotics.GandhZeroScore
open Asymptotics.GandhZeroMoments Asymptotics.GandhZeroExpansion
open Asymptotics.GandhZeroDisplacement Asymptotics.GandhZeroTaylor

namespace Asymptotics.GandhZeroLaw

noncomputable section

variable {d : ℕ} {g : ℝ} {p : V}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "E" => EuclideanSpace ℝ (Fin d)

def obs {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i ω

private theorem deviations (hg : g ≠ 0) (hp : p ∈ D)
    (s : IIDSample P (μ g p)) {δ : ℝ} (hδ : 0 < δ)
    {F : ℝ → ℝ} {a : ℝ} (hf : Measurable F) (h : Mean F a) :
    Tendsto (fun n ↦ P {ω | ¬ fluct (Z g p ∘ obs s n ω) F a ≤ n * δ}) atTop (𝓝 0) := by
  have hz := GandhZeroScore.normal hg hp
  have hm := hf.comp (meas g p)
  have hi := hz.integrable_comp h.1
  have ht := s.empiricalMean_tendsto_ae hm hi
  rw [hz.integral_comp h.1.aestronglyMeasurable,h.2] at ht
  have he : TendstoInMeasure P (empiricalMean s (F ∘ Z g p)) atTop (fun _ ↦ a) := by
    apply tendstoInMeasure_of_tendsto_ae _ ht
    intro n
    apply AEMeasurable.aestronglyMeasurable
    unfold empiricalMean
    have hm' (i : ℕ) := hm.comp_aemeasurable (s.law i).aemeasurable
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm' i).const_smul ((n:ℝ)⁻¹)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    ((tendstoInMeasure_iff_dist.mp he) _ hδ)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hω
  change δ ≤ dist (empiricalMean _ _ n ω) a
  have hn' : 0 < (n:ℝ) := by positivity
  rw [Real.dist_eq,empiricalMean,smul_eq_mul,← div_eq_inv_mul,
    div_sub' hn'.ne',abs_div,abs_of_pos hn',le_div_iff₀ hn']
  have hx := lt_of_not_ge (show ¬ fluct (Z g p ∘ obs s n ω) F a ≤ n * δ from hω)
  rw [← Fin.sum_univ_eq_sum_range]
  simp only [fluct,obs,Function.comp_apply] at hx
  simpa [mul_comm] using hx.le

theorem good_event (hg : g ≠ 0) (hp : p ∈ D) (e : E →L[ℝ] V)
    (s : IIDSample P (μ g p)) :
    ∃ M > 0, ∀ δ > 0, Tendsto (fun n ↦ P {ω | ¬ Good g p e (obs s n ω) δ M})
      atTop (𝓝 0) := by
  let H := envelope g (K g p e)
  let b := ∫ z, H z ∂N
  have hh : Mean H b := ⟨envelope_finite _ _,rfl⟩
  have mh : Measurable H := by unfold H envelope cost W; fun_prop
  have ht := deviations hg hp s zero_lt_one mh hh
  refine ⟨|b| + 1,by positivity,fun δ hδ ↦ ?_⟩
  have ha := deviations hg hp s hδ (by unfold A W; fun_prop) (meanA hg)
  have hb := deviations hg hp s hδ (by unfold B W; fun_prop) (meanB g)
  have hc := deviations hg hp s hδ (by unfold C; fun_prop) (meanC g)
  have hu (i : ℕ) : ∀ᵐ ω ∂P, 0 < pdf g (s.obs i ω) p := by
    have hr : ∀ᵐ x ∂P.map (s.obs i), 0 < pdf g x p := by
      rw [(s.law i).map_eq]
      exact (model hg hp).pos
    exact ae_of_ae_map (s.law i).aemeasurable hr
  have h := ((ht.add ha).add hb).add hc
  simp only [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  let bad := fun (F : ℝ → ℝ) (a r : ℝ) ↦
    {ω | ¬ fluct (Z g p ∘ obs s n ω) F a ≤ n*r}
  let Y := bad H b 1
  let Y₁ := bad (A g) ((1 + (g⁻¹)^2) * mg (-2*g)) δ
  let Y₂ := bad (B g) (-2 * (g⁻¹)^2 * mg (-g)) δ
  let Y₃ := bad (C g) ((g⁻¹)^2) δ
  apply le_trans (b := P (Y ∪ Y₁ ∪ Y₂ ∪ Y₃))
  · apply measure_mono_ae
    filter_upwards [ae_all_iff.mpr hu] with ω hω
    intro hn
    by_contra hc'
    simp only [Y,Y₁,Y₂,Y₃,bad,mem_union,mem_ofPred_eq,not_or,not_not] at hc'
    apply hn
    refine ⟨fun i ↦ hω i,?_,hc'.1.1.2,hc'.1.2,hc'.2⟩
    have h0 := (abs_le.mp hc'.1.1.1).2
    change ∑ i, H ((Z g p ∘ obs s n ω) i) ≤ _
    linarith [mul_le_mul_of_nonneg_left (le_abs_self b) (Nat.cast_nonneg (α := ℝ) n)]
  · exact (measure_union_le _ _).trans (add_le_add
      ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)

end
end Asymptotics.GandhZeroLaw
end
