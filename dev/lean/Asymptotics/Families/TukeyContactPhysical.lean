module

public import Asymptotics.Families.TukeyContactLaw
public import Asymptotics.Basic.Argmax
import all Asymptotics.Families.TukeyHeldLocationJump
import all Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Global held-scale location law in physical units

## Deviations

The true scale and shape are fixed. The existence result also applies
to shape two, where the distributional conclusion is excluded.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda
open Threshold
variable {n : ℕ} {l : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ : ℝ}

def PhysicalLocationFits (s : IIDSample P (boundedQuantileLaw μ σ l))
    (m : EstimatorSequence Ω ℝ) :=
  ∀ n > 0, ∀ᵐ ω ∂P, ∃ p : Fin n → ℝ,
    (m.estimate n ω, p) ∈ heldScaleGraph (fun i ↦ s.obs i ω) l σ ∧
    ∀ v (q : Fin n → ℝ), (v, q) ∈ heldScaleGraph (fun i ↦ s.obs i ω) l σ →
      graphLikelihood l σ (v, q) ≤ graphLikelihood l σ (m.estimate n ω, p)

theorem heldScale_contact_exists (hs : 0 < σ) (hl : 1 < l)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) : ∃ m, PhysicalLocationFits s m := by
  let h := zero_lt_one.trans hl
  let I := Icc (0:ℝ) 1
  let line (a b t : ℝ) := a + (b-a)*t
  let F (n : ℕ) (z : (Fin n → ℝ) × ℝ × ℝ) (t : ℝ) :=
    ∑ i, clampLog h (z.1 i) (line z.2.1 z.2.2 t, σ)
  have hc (n : ℕ) : Continuous (fun z : ((Fin n → ℝ) × ℝ × ℝ) × ℝ ↦ F n z.1 z.2) := by
    unfold F
    apply continuous_finsetSum
    intro i _
    apply Continuous.log
    · unfold clampedDensity
      apply Continuous.div_const
      apply (weight_continuousOn l).comp_continuous _ (fun _ ↦ clampedCDF_mem h _)
      apply (clampedCDF_continuous h).comp
      dsimp only [line]
      fun_prop
    · exact fun _ ↦ (clampedDensity_pos hl hs _ _).ne'
  choose f hf hmax using fun n ↦ exists_measurable_argmax_on_compact (F := F n)
    (I := I) isCompact_Icc ⟨0, by simp [I]⟩ (hc n)
  let g (n : ℕ) (x : Fin n → ℝ) :=
    if hn : 0 < n then
      let a := UnivariateML.Endpoint.sampleMax hn x - σ/l
      let b := UnivariateML.Endpoint.sampleMin hn x + σ/l
      line a b (f n (x,a,b))
    else 0
  have hg (n : ℕ) : Measurable (g n) := by
    unfold g
    by_cases hn : 0 < n
    · simp only [dite_eq_left hn]
      have ha := (Contact.hi_meas hn).sub_const (σ/l)
      have hb := (Contact.lo_meas hn).add_const (σ/l)
      exact ha.add ((hb.sub ha).mul ((hf n).comp (measurable_id.prodMk (ha.prodMk hb))))
    · simp only [dite_eq_right hn]
      exact measurable_const
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hobs (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ g n fun i ↦ obs i ω, fun n ↦
    (hg n).comp (Measurable.of_eval fun i : Fin n ↦ hobs i)⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo (leftEdge μ σ l) (rightEdge μ σ l) :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff measurableSet_Ioo.mem).mpr (bounded_support hs h)
  filter_upwards [he, hsupp] with ω hω hx
  let x (i : Fin n) := s.obs i ω
  let a := UnivariateML.Endpoint.sampleMax hn x - σ/l
  let b := UnivariateML.Endpoint.sampleMin hn x + σ/l
  let z := (x,a,b)
  have hab : a < b := by
    obtain ⟨i, hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
    obtain ⟨j, hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    unfold a b
    rw [← hi, ← hj]
    unfold x
    unfold leftEdge rightEdge at hx
    linarith [(hx i).1, (hx j).2]
  have feas (v : ℝ) : (∃ p, (v,p) ∈ heldScaleGraph x l σ) ↔ v ∈ Icc a b := by
    have hh := held_scale_location_feasible_iff hs h s hn ω v
    rw [sampleMin_eq_fin s hn, sampleMax_eq_fin s hn] at hh
    exact hh
  have hr : line a b (f n z) ∈ Icc a b := by
    obtain ⟨ht, ht'⟩ := (hmax n z).1
    unfold line
    constructor <;> nlinarith
  obtain ⟨p, hp⟩ := (feas _).mpr hr
  have heq : g n (fun i ↦ obs i ω) = line a b (f n z) := by
    rw [show (fun i : Fin n ↦ obs i ω) = x from funext fun i ↦ (hω i).symm]
    simp only [g, dite_eq_left hn]
    rfl
  simp only [heq]
  refine ⟨p, hp, ?_⟩
  intro v q hq
  have hv := (feas v).mp ⟨q,hq⟩
  have hd := sub_pos.mpr hab
  have ht : (v-a)/(b-a) ∈ I :=
    ⟨div_nonneg (sub_nonneg.mpr hv.1) hd.le, (div_le_one hd).mpr (by linarith [hv.2])⟩
  have hline : line a b ((v-a)/(b-a)) = v := by unfold line; field_simp; ring
  have hh := (hmax n z).2 ht
  change F n z ((v-a)/(b-a)) ≤ F n z (f n z) at hh
  have pos (w : ℝ) (r : Fin n → ℝ) (hw : (w,r) ∈ heldScaleGraph x l σ) :
      0 < graphLikelihood l σ (w,r) :=
    Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hw i).1).mpr (Or.inl (not_lt.mpr hl.le))) hs
  apply (log_le_log_iff (pos v q hq) (pos _ p hp)).mp
  rw [clampLog_graph hl x hs q hq, clampLog_graph hl x hs p hp]
  simpa only [F, z, hline] using hh


/-- Any measurable global maximizing location, at the actual location
and scale of the data, has the standard Laplace limit in n/σ units. -/
theorem heldScale_contact_physical_limit (hs : 0 < σ) (hl : 1 < l) (hne : l ≠ 2)
    (s : IIDSample P (boundedQuantileLaw μ σ l)) (m : EstimatorSequence Ω ℝ)
    (hm : PhysicalLocationFits s m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ) * (m.estimate n ω - μ) / σ)
      atTop id (fun _ ↦ P) symmetricContactLaw := by
  let g := fun x : ℝ ↦ (x-μ)/σ
  have hg : Measurable g := by unfold g; fun_prop
  have he : (boundedQuantileLaw μ σ l).map g = boundedQuantileLaw 0 1 l := by
    unfold boundedQuantileLaw
    rw [Measure.map_map hg (((quantile_continuous (zero_lt_one.trans hl)).const_mul σ).const_add μ
      |>.measurable)]
    congr 1
    funext u
    simp [g, hs.ne']
  let t : IIDSample P (boundedQuantileLaw 0 1 l) :=
    { obs := fun i ω ↦ g (s.obs i ω)
      independent := s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)
      law := fun i ↦ by
        rw [← he]
        exact (show HasLaw g ((boundedQuantileLaw μ σ l).map g) (boundedQuantileLaw μ σ l)
          from ⟨hg.aemeasurable, rfl⟩).comp (s.law i) }
  let r : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ g (m.estimate n ω), fun n ↦ hg.comp (m.measurable_estimate n)⟩
  have hr : HeldScaleLocationFits t r := by
    intro n hn
    filter_upwards [hm n hn] with ω hw
    obtain ⟨p, hp, hm'⟩ := hw
    refine ⟨p, fun i ↦ ⟨(hp i).1, ?_⟩, ?_⟩
    · change (m.estimate n ω - μ)/σ + 1 * quantile l (p i) = (s.obs i ω - μ)/σ
      have hq : m.estimate n ω + σ * quantile l (p i) = s.obs i ω := (hp i).2
      rw [← hq]
      field_simp
      ring
    intro v q hq
    have hv : (μ + σ*v, q) ∈ heldScaleGraph (fun i ↦ s.obs i ω) l σ := by
      intro i
      refine ⟨(hq i).1, ?_⟩
      have hj : v + 1 * quantile l (q i) = (s.obs i ω - μ)/σ := (hq i).2
      change μ + σ*v + σ * quantile l (q i) = s.obs i ω
      linarith [(eq_div_iff hs.ne').mp hj]
    have hh := hm' _ q hv
    simp only [graphLikelihood, Finset.prod_div_distrib, Finset.prod_const,
      Finset.card_univ, Fintype.card_fin] at hh
    simpa [graphLikelihood] using (div_le_div_iff_of_pos_right (pow_pos hs n)).mp hh
  have hh := heldScale_contact_limit hl hne t r hr
  simpa only [r, g, mul_div_assoc] using hh

end Asymptotics.TukeyLambdaRegular
end
end
