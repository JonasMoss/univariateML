module

public import Asymptotics.Families.GenBetaJointBasic
public import Asymptotics.Families.GenBetaJointAgreement
public import Asymptotics.Families.GenBetaJointRegular

set_option linter.style.header false

/-!
# Uniqueness for joint beta fits with a moving endpoint

A gap off every neighborhood localizes all maximizers at once. After
dropping the held edge shape the candidate set is convex, so that
strict concavity rules out two different global fits. The same argument
applies to both the regular and mixed-rate charts.

## Deviations

An exact fit and exterior gaps are inputs. The conclusion holds with
probability tending to one for a fixed held edge shape above one.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJointUnique

open GenBetaPowerLocal GenBetaMoving GenBetaJoint GenBetaJointAgreement

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ} {φ : E → ℝ × V}

local notation "F" => EuclideanSpace ℝ (Fin k)

private theorem chart_affine {d : ℕ} {A : F →L[ℝ] EuclideanSpace ℝ (Fin d)}
    {u : EuclideanSpace ℝ (Fin d)} {v : F} (x y : F) {a b : ℝ} (hab : a + b = 1) :
    Held.chart A u v (a • x + b • y) = a • Held.chart A u v x + b • Held.chart A u v y := by
  unfold Held.chart
  simp only [map_sub, map_add, map_smul]
  rw [show b = 1 - a by linarith]
  module

theorem regular_segment (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    Convex ℝ (range (GenBetaJointRegular.chart t p e)) := by
  rintro _ ⟨x,rfl⟩ _ ⟨y,rfl⟩ a b _ _ hab
  refine ⟨a • x + b • y, ?_⟩
  simp only [GenBetaJointRegular.chart, freeChart, chart_affine x y hab]
  refine Prod.ext ?_ ?_
  · simp only [Prod.fst_add, Prod.smul_fst, PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
    linear_combination t * hab
  · rfl

theorem mixed_segment (t : ℝ) (p : V) (e : Fin k ↪ Fin 3) :
    Convex ℝ (range (fun z : ℝ × F ↦ (z.1 - t, nuisance p e z.2))) := by
  rintro _ ⟨x,rfl⟩ _ ⟨y,rfl⟩ a b _ _ hab
  refine ⟨a • x + b • y, Prod.ext ?_ ?_⟩
  · simp only [Prod.fst_add, Prod.smul_fst, smul_eq_mul]
    linear_combination t * hab
  · exact chart_affine x.2 y.2 hab

private noncomputable def proj (z : ℝ × V) : V := !₂[z.1, z.2 0, z.2 1]

private theorem proj_continuous : Continuous proj := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact (PiLp.continuous_apply 2 _ 0).comp continuous_snd
  · exact (PiLp.continuous_apply 2 _ 1).comp continuous_snd

private theorem recover (hh : ∀ z, (φ z).2 2 = p 2) (x : E) :
    (!₂[proj (φ x) 1, proj (φ x) 2, p 2] : V) = (φ x).2 := by
  ext i
  fin_cases i
  · rfl
  · rfl
  · exact (hh x).symm

private theorem convex_image (hseg : Convex ℝ (range φ)) :
    Convex ℝ ((proj ∘ φ) '' region φ) := by
  rintro _ ⟨x,hx,rfl⟩ _ ⟨y,hy,rfl⟩ a b ha hb hab
  obtain ⟨z,hz⟩ := hseg (mem_range_self x) (mem_range_self y) ha hb hab
  refine ⟨z,?_,?_⟩
  · change (φ z).2 ∈ positiveDomain
    rw [hz]
    have h (i : Fin 3) (h1 : 0 < (φ x).2 i) (h2 : 0 < (φ y).2 i) :
        0 < (a • φ x + b • φ y).2 i :=
      (convex_Ioi (𝕜 := ℝ) (0 : ℝ)) h1 h2 ha hb hab
    exact ⟨h 0 hx.1 hy.1, h 1 hx.2.1 hy.2.1, h 2 hx.2.2 hy.2.2⟩
  · rw [Function.comp_apply, hz]
    ext i
    fin_cases i <;> rfl

omit [IsProbabilityMeasure P] in
private theorem unique_in_ball (hp : p ∈ positiveDomain) {b : E} (ht : φ b = (0, p))
    (hh : ∀ z, (φ z).2 2 = p 2) (hinj : Function.Injective φ)
    (hseg : Convex ℝ (range φ)) (s : IIDSample P (law p))
    {r : ℝ} {n : ℕ} {ω : Ω}
    (hc : StrictConcaveOn ℝ (Metric.ball (proj (0, p)) r ∩
      {z | ∀ i : Fin n, z 0 < exp (s.obs i ω)})
      (fun z ↦ ∑ i : Fin n, logKernel !₂[z 1, z 2, p 2] (exp (s.obs i ω) - z 0)))
    (hl : ∀ z ∈ region φ, IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) z →
      proj (φ z) ∈ Metric.ball (proj (0, p)) r)
    {x y : E}
    (hx : x ∈ region φ ∧ IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) x)
    (hy : y ∈ region φ ∧ IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) y) :
    x = y := by
  let K := (Metric.ball (proj (0, p)) r ∩ {z | ∀ i : Fin n, z 0 < exp (s.obs i ω)}) ∩
    ((proj ∘ φ) '' region φ)
  let f (z : V) := ∑ i : Fin n, logKernel !₂[z 1, z 2, p 2] (exp (s.obs i ω) - z 0)
  have hc' : StrictConcaveOn ℝ K f := hc.subset inter_subset_left (hc.1.inter (convex_image hseg))
  have hv (u : E) (hu : ∀ i : Fin n, (φ u).1 < exp (s.obs i ω)) :
      extendedTotal s (criterion φ) n ω u = (f (proj (φ u)) : EReal) := by
    rw [total_eq, ite_eq_left hu]
    simp only [f, recover hh u]
    rfl
  have hb : b ∈ region φ := by
    change (φ b).2 ∈ positiveDomain
    rwa [ht]
  have hmax (z : E) (hz : z ∈ region φ ∧
      IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) z) :
      proj (φ z) ∈ K ∧ IsMaxOn f K (proj (φ z)) := by
    have hf : ∀ i : Fin n, (φ z).1 < exp (s.obs i ω) := by
      by_contra h
      have hle : extendedTotal s (criterion φ) n ω b ≤ extendedTotal s (criterion φ) n ω z :=
        hz.2 hb
      rw [hv b (by intro i; rw [ht]; exact exp_pos _), total_eq, ite_eq_right h] at hle
      exact (EReal.coe_ne_bot _ (le_bot_iff.mp hle))
    refine ⟨⟨⟨hl z hz.1 hz.2,hf⟩,⟨z,hz.1,rfl⟩⟩,?_⟩
    rintro _ ⟨⟨_,hg⟩,u,hu,rfl⟩
    have he : extendedTotal s (criterion φ) n ω u ≤ extendedTotal s (criterion φ) n ω z :=
      hz.2 hu
    rw [hv u hg, hv z hf] at he
    exact EReal.coe_le_coe_iff.mp he
  obtain ⟨hx',hm⟩ := hmax x hx
  obtain ⟨hy',hn⟩ := hmax y hy
  have he := hc'.eq_of_isMaxOn hm hn hx' hy'
  apply hinj
  refine Prod.ext (congrArg (fun v : V ↦ v 0) he) ?_
  rw [← recover hh x, ← recover hh y, he]

/-- All maximizers agree on one event with probability tending to one. -/
theorem global_unique [TopologicalSpace E] [MeasurableSpace E]
    (hp : p ∈ positiveDomain) (hq : 1 < p 2) {b : E}
    (hc : Continuous φ) (ht : φ b = (0, p)) (hh : ∀ z, (φ z).2 2 = p 2)
    (hinj : Function.Injective φ) (hseg : Convex ℝ (range φ)) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 b, ∃ δ > 0, ExteriorGap P (extendedTotal s (criterion φ)) (region φ) K δ)
    (hex : ∃ m, ExactMaximum P (extendedTotal s (criterion φ)) (region φ) m) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region φ ∧
      IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) q}) atTop (𝓝 0) := by
  obtain ⟨r,hr,A,hA,_,hstrict⟩ :=
    GenBetaJointCurvature.strictConcave_event_all hp hq (physicalSample 0 p s)
  simp only [physicalSample_obs, zero_add] at hstrict
  let K := region φ ∩ (proj ∘ φ) ⁻¹' Metric.ball (proj (0, p)) r
  have hK : K ∈ 𝓝 b := by
    have h1 : IsOpen (region φ) := isOpen_positiveDomain.preimage hc.snd
    apply (h1.inter (Metric.isOpen_ball.preimage (proj_continuous.comp hc))).mem_nhds
    change (φ b).2 ∈ positiveDomain ∧ proj (φ b) ∈ Metric.ball (proj (0, p)) r
    rw [ht]
    exact ⟨hp, Metric.mem_ball_self hr⟩
  obtain ⟨δ,hδ,B,hB,hgap⟩ := hg K hK
  obtain ⟨m,hm⟩ := hex
  let C (n : ℕ) := {ω | m.estimate n ω ∈ region φ ∧
    IsMaxOn (extendedTotal s (criterion φ) n ω) (region φ) (m.estimate n ω)}
  have hC : Tendsto (fun n ↦ P (C n)ᶜ) atTop (𝓝 0) := hm
  have h := (hA.add hB).add hC
  rw [zero_add, zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine le_trans (b := P (((A n)ᶜ ∪ (B n)ᶜ) ∪ (C n)ᶜ)) (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hn
  obtain ⟨h12,h3⟩ := not_or.mp hn
  obtain ⟨h1,h2⟩ := not_or.mp h12
  have hmax : ω ∈ C n := not_not.mp h3
  apply hω
  refine ⟨m.estimate n ω, hmax, fun z hz ↦ ?_⟩
  apply unique_in_ball hp ht hh hinj hseg s (hstrict n ω (not_not.mp h1)) _ hz hmax
  intro x hx hu
  have hmem : x ∈ K := by
    by_contra he
    obtain ⟨y,hy,hlt⟩ := hgap n ω (not_not.mp h2) x ⟨hx,he⟩
    exact hlt.not_ge ((hu hy.1).trans (le_add_of_nonneg_right (by positivity)))
  exact hmem.2

end Asymptotics.GenBetaJointUnique
end
