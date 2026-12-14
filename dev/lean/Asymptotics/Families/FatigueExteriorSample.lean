module

public import Asymptotics.Families.FatigueExterior
public import Asymptotics.Confine.Restriction

set_option linter.style.header false

/-!
# Sample bounds for the Birnbaum–Saunders exterior

## Deviations

The law here can be any full-support probability on log excesses.
Integrability of the reference log likelihood is an explicit input.
-/

public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.FatigueExterior

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem small_cutoff (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    ∃ h : ℝ, 0 < h ∧ (∫ y, small h (exp y) ∂ν) < 1/6 := by
  let H (n : ℕ) := exp (-(n:ℝ))
  have ht : Tendsto H atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp tendsto_natCast_atTop_atTop)
  have h : Tendsto (fun n ↦ ∫ y, small (H n) (exp y) ∂ν) atTop
      (𝓝 (∫ _ : ℝ, (0:ℝ) ∂ν)) := by
    apply tendsto_integral_of_dominated_convergence (fun _ : ℝ ↦ (1:ℝ))
    · intro n
      exact (Measurable.ite (measurableSet_lt measurable_exp measurable_const)
        measurable_const measurable_const).aestronglyMeasurable
    · exact integrable_const _
    · exact fun n ↦ ae_of_all _ fun y ↦ by unfold small; split <;> simp
    · refine ae_of_all _ fun y ↦ tendsto_const_nhds.congr' ?_
      have hh : Tendsto (fun n ↦ 2*H n) atTop (𝓝 0) := by
        simpa using ht.const_mul 2
      filter_upwards [hh.eventually (gt_mem_nhds (exp_pos y))] with n hn
      exact (ite_eq_right (not_lt.mpr hn.le)).symm
  rw [integral_zero] at h
  obtain ⟨n,hn⟩ := (h.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/6))).exists
  exact ⟨H n,exp_pos _,hn⟩

theorem sample_event (s : IIDSample P ν) (hν : volume ≪ ν)
    {B : ℝ} (hB : 0 < B) {f : ℝ → ℝ} (hm : Measurable f) (hi : Integrable f ν) :
    ∃ h ρ l : ℝ, 0 < h ∧ 0 < ρ ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧ ∀ n ω, ω ∈ G n →
      0 < n ∧ (∃ i ∈ Finset.range n, exp (s.obs i ω) ≤ h) ∧
      (∑ i ∈ Finset.range n, small h (exp (s.obs i ω))) ≤ n * (1/6 : ℝ) ∧
      (n : ℝ)*ρ ≤ ∑ i ∈ Finset.range n, large h B (exp (s.obs i ω)) ∧
      (n : ℝ)*(l+1) ≤ ∑ i ∈ Finset.range n, f (s.obs i ω) := by
  obtain ⟨h,hh,hs⟩ := small_cutoff ν
  let a (u y : ℝ) := small u (exp y)
  let b (y : ℝ) := large h B (exp y)
  have ma (u : ℝ) : Measurable (a u) :=
    Measurable.ite (measurableSet_lt measurable_exp measurable_const)
      measurable_const measurable_const
  have mb : Measurable b :=
    Measurable.ite (measurableSet_le measurable_const measurable_exp)
      measurable_const measurable_const
  have ia (u : ℝ) : Integrable (a u) ν :=
    (integrable_const (1:ℝ)).mono' (ma u).aestronglyMeasurable
      (ae_of_all _ fun y ↦ by unfold a small; split <;> simp)
  have ib : Integrable b ν :=
    (integrable_const (1:ℝ)).mono' mb.aestronglyMeasurable
      (ae_of_all _ fun y ↦ by unfold b large; split <;> simp)
  have ha : 0 < ∫ y, a (h/2) y ∂ν := by
    apply (integral_pos_iff_support_of_nonneg (fun y ↦ by
      unfold a small; split <;> norm_num) (ia (h/2))).mpr
    apply pos_of_ne_zero
    intro he
    apply (isOpen_Iio.measure_pos volume (nonempty_Iio (a:=log h))).ne'
    apply measure_mono_null _ (hν he)
    intro y hy
    have hy' := (lt_log_iff_exp_lt hh).mp (mem_Iio.mp hy)
    simp [Function.mem_support,a,small,show exp y < 2*(h/2) by linarith]
  have hb : 0 < ∫ y, b y ∂ν := by
    apply (integral_pos_iff_support_of_nonneg (fun y ↦ by
      unfold b large; split <;> norm_num) ib).mpr
    apply pos_of_ne_zero
    intro he
    apply (isOpen_Ioi.measure_pos volume (nonempty_Ioi (a:=log (h+2*B+1)))).ne'
    apply measure_mono_null _ (hν he)
    intro y hy
    have hy' := (log_lt_iff_lt_exp (by positivity : 0 < h+2*B+1)).mp (mem_Ioi.mp hy)
    simp [Function.mem_support,b,large,hy'.le]
  let ρ := (∫ y, b y ∂ν)/2
  let l := (∫ y, f y ∂ν)-2
  let G (n : ℕ) := {ω | 0 < empiricalMean s (a (h/2)) n ω} ∩
    {ω | empiricalMean s (a h) n ω < 1/6} ∩
    {ω | ρ < empiricalMean s b n ω} ∩ {ω | l+1 < empiricalMean s f n ω}
  have mm {g : ℝ → ℝ} (mg : Measurable g) (n : ℕ) :
      AEMeasurable (empiricalMean s g n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ mg.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  refine ⟨h,ρ,l,hh,half_pos hb,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      exact (((nullMeasurableSet_lt aemeasurable_const (mm (ma _) n)).inter
        (nullMeasurableSet_lt (mm (ma _) n) aemeasurable_const)).inter
        (nullMeasurableSet_lt aemeasurable_const (mm mb n))).inter
        (nullMeasurableSet_lt aemeasurable_const (mm hm n))
    filter_upwards [s.empiricalMean_tendsto_ae (ma (h/2)) (ia _),
      s.empiricalMean_tendsto_ae (ma h) (ia _), s.empiricalMean_tendsto_ae mb ib,
      s.empiricalMean_tendsto_ae hm hi] with ω h1 h2 h3 h4
    filter_upwards [h1.eventually (lt_mem_nhds ha),h2.eventually (gt_mem_nhds hs),
      h3.eventually (lt_mem_nhds (half_lt_self hb)),
      h4.eventually (lt_mem_nhds (show l+1 < ∫ y, f y ∂ν by unfold l; linarith))]
      with n hn1 hn2 hn3 hn4
    exact ⟨⟨⟨hn1,hn2⟩,hn3⟩,hn4⟩
  rintro n ω ⟨⟨⟨h1,h2⟩,h3⟩,h4⟩
  have hn : 0 < n := Nat.pos_of_ne_zero (by rintro rfl; simp [empiricalMean] at h1)
  have hn' : 0 < (n:ℝ) := by positivity
  simp only [mem_ofPred_eq,empiricalMean,smul_eq_mul] at h1 h2 h3 h4
  refine ⟨hn,?_,(inv_mul_lt_iff₀ hn').mp h2 |>.le,
    (lt_inv_mul_iff₀ hn').mp h3 |>.le,(lt_inv_mul_iff₀ hn').mp h4 |>.le⟩
  by_contra! he
  have hz : ∀ i ∈ Finset.range n, a (h/2) (s.obs i ω) = 0 := fun i hi ↦
    ite_eq_right (by linarith [he i hi])
  rw [Finset.sum_eq_zero hz,mul_zero] at h1
  exact lt_irrefl _ h1

end Asymptotics.FatigueExterior
end
