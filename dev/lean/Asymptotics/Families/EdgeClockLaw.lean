module

public import Asymptotics.Families.EdgeJoint
public import Asymptotics.Families.EdgeRaceLimit

set_option linter.style.header false

/-! # Law of compact marks along the exponential clock

A sum over a finite exponential race has the same law as the symmetric
sum over independent exponentials at the given rate. The latter has the
compact marked Poisson limit. The races converge almost surely on a
single spacing space, so uniqueness of weak limits identifies the law
of the entire marked window on that space.

## Deviations

The mark function is continuous with values in the continuous functions
on a compact metric space. It vanishes above a common finite cutoff.
-/

public section

open Real Set Filter MeasureTheory ProbabilityTheory Topology
open scoped ENNReal
namespace Asymptotics.ThinEdge
open Twopiece4ExponentialRace HalfFacePathLaw HalfPoissonFiniteLaw

variable {T : Type*} [MetricSpace T] [CompactSpace T] {g : ℝ → C(T, ℝ)} {c R : ℝ}

private noncomputable def expSample (c : ℝ) [IsProbabilityMeasure (expMeasure c)] :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ expMeasure c)) (expMeasure c) where
  obs i ω := ω i
  independent := by
    rw [iIndepFun_iff_map_fun_eq_infinitePi_map (by fun_prop)]
    change (Measure.infinitePi (fun _ : ℕ ↦ expMeasure c)).map id = _
    rw [Measure.map_id]
    simp_rw [Measure.infinitePi_map_eval]
  law i := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure c) i).hasLaw

private theorem exp_prefix (c : ℝ) [IsProbabilityMeasure (expMeasure c)] (n : ℕ) :
    (Measure.infinitePi (fun _ : ℕ ↦ expMeasure c)).map
      (fun w ↦ fun i : Fin n ↦ w i.val) = product n c := by
  rw [Measure.map_infinitePi_infinitePi_of_inj Fin.val_injective, Measure.infinitePi_eq_pi]
  rfl

private theorem symmetric_map {E : Type*} [MeasurableSpace E] (hc : 0 < c)
    {n : ℕ} {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (e : Equiv.Perm (Fin n)) x, f (x ∘ e) = f x) :
    (product n 1).map (f ∘ arrivals n c) = (product n c).map f := by
  have ha := hf.comp (arrivals_measurable n c)
  ext A hA
  rw [Measure.map_apply ha hA, Measure.map_apply hf hA]
  let F := (f ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞)
  have hF : Measurable F := measurable_const.indicator (hf hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n → ℝ) : F (x ∘ e) = F x := by
    have hmem : (x ∘ e) ∈ f ⁻¹' A ↔ x ∈ f ⁻¹' A := by
      change f (x ∘ e) ∈ A ↔ f x ∈ A
      rw [hs]
    by_cases hx : x ∈ f ⁻¹' A
    · unfold F
      rw [indicator_of_mem hx, indicator_of_mem (hmem.mpr hx)]
      rfl
    · unfold F
      rw [indicator_of_notMem hx, indicator_of_notMem (mt hmem.mp hx)]
  have hh := arrivals_lintegral n hc F hF hsym
  change (∫⁻ x, ((f ∘ arrivals n c) ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞) x
    ∂product n 1) = ∫⁻ x, (f ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞) x ∂product n c at hh
  rwa [lintegral_indicator_one (ha hA), lintegral_indicator_one (hf hA)] at hh

theorem raceMarks_measurable (c : ℝ) (hg : Measurable g) (n : ℕ) :
    Measurable (raceMarks c g n) := by
  have hm := (arrivals_measurable n c).comp
    (Measurable.of_eval (fun i : Fin n ↦ measurable_pi_apply (i.val : ℕ))
      (f := fun w : ℕ → ℝ ↦ fun j : Fin n ↦ w j.val))
  exact Finset.measurable_fun_sum _ fun i _ ↦
    hg.comp (((measurable_pi_apply i).comp hm).const_mul _)

private theorem raceMarks_map [IsProbabilityMeasure (expMeasure c)] (hc : 0 < c)
    (hg : Measurable g) (n : ℕ) :
    spacingLaw.map (raceMarks c g n) =
      (Measure.infinitePi (fun _ : ℕ ↦ expMeasure c)).map (markPath (expSample c) g n) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let f := fun x : Fin n → ℝ ↦ ∑ i, g (n * x i)
  have hf : Measurable f := Finset.measurable_fun_sum _ fun i _ ↦
    hg.comp ((measurable_pi_apply i).const_mul _)
  have hs (e : Equiv.Perm (Fin n)) (x : Fin n → ℝ) : f (x ∘ e) = f x :=
    Equiv.sum_comp e (fun i ↦ g (n * x i))
  let p := fun w : ℕ → ℝ ↦ fun j : Fin n ↦ w j.val
  have hp : Measurable p := Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  change spacingLaw.map ((f ∘ arrivals n c) ∘ p) =
    (Measure.infinitePi (fun _ : ℕ ↦ expMeasure c)).map (f ∘ p)
  rw [← Measure.map_map (hf.comp (arrivals_measurable n c)) hp, ← Measure.map_map hf hp,
    spacingLaw, exp_prefix, exp_prefix]
  exact symmetric_map hc hf hs

private theorem raceMarks_weak (hc : 0 < c) (hR : 0 < R) (hg : Continuous g)
    (hz : ∀ x, R < x → g x = 0) :
    let _ := compound_probability (c := c) hR hg.measurable
    TendstoInDistribution (raceMarks c g) atTop id (fun _ ↦ spacingLaw) (compound c R g) := by
  classical
  let _ := isProbabilityMeasure_expMeasure hc
  let _ := compound_probability (c := c) hR hg.measurable
  let p := fun x : ℝ ↦ c * exp (-(c * x))
  have he : expMeasure c = (volume.restrict (Ioi (0 : ℝ))).withDensity
      (fun x ↦ ENNReal.ofReal (p x)) := by
    rw [TauCeti.Probability.expMeasure_eq_withDensity_restrict_Ioi]
    apply withDensity_congr_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    rw [exponentialPDF_eq, ite_eq_left (mem_Ioi.mp hx).le]
  have hb (x : ℝ) (hx : 0 < x) : p x ≤ c :=
    mul_le_of_le_one_right hc.le (exp_le_one_iff.mpr (neg_nonpos.mpr (mul_pos hc hx).le))
  obtain ⟨Q, hQ, hchar⟩ := marked_path_limit (p := p) (by unfold p; fun_prop)
    (fun _ ↦ by unfold p; positivity) hc (by simp [p]) hb hR he (expSample c) g
    hg.measurable hg.continuousOn hz
  have heq : (Q : Measure C(T, ℝ)) = compound c R g := ext_projection _ _ fun I a ↦
    (hchar I a).trans (compound_char hc hR hg.measurable I a).symm
  have ht : TendstoInDistribution (raceMarks c g) atTop id (fun _ ↦ spacingLaw)
      (Q : Measure C(T, ℝ)) := by
    refine ⟨fun n ↦ (raceMarks_measurable c hg.measurable n).aemeasurable,
      measurable_id.aemeasurable, ?_⟩
    apply hQ.tendsto.congr'
    filter_upwards with n
    exact Subtype.ext (raceMarks_map hc hg.measurable n).symm
  simpa only [heq] using ht

theorem clockMarks_law (hc : 0 < c) (hR : 0 < R) (hg : Continuous g)
    (hz : ∀ x, R < x → g x = 0) :
    HasLaw (clockMarks c g) (compound c R g) spacingLaw := by
  let _ := compound_probability (c := c) hR hg.measurable
  have h := raceMarks_limit hc hg hz
  have hm (n : ℕ) := (raceMarks_measurable c hg.measurable n).aemeasurable (μ := spacingLaw)
  have hl := aemeasurable_of_tendsto_metrizable_ae atTop hm h
  have hw := tendstoInDistribution_of_ae_tendsto hm hl h
  have he := tendstoInDistribution_unique (raceMarks c g) hw (raceMarks_weak hc hR hg hz)
  exact ⟨hl, he.trans Measure.map_id⟩

end Asymptotics.ThinEdge
