module

public import Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Edge.FractionalPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A single fractional FKML endpoint and a central score

## Deviations
Issues #114 and #142. The score CLT is an input. These are joint finite-dimensional
likelihood records, before transfer to a fitted endpoint.
-/

@[expose] public section
noncomputable section
open Filter Set MeasureTheory ProbabilityTheory Topology
open Asymptotics.Edge.Joint RealInnerProductSpace
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Window
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint.Marks
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

section
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {m : ℕ}
  {G : Type*} [NormedAddCommGroup G] [NormedSpace ℝ G] [CompleteSpace G]
  [SecondCountableTopology G]
  [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
  {F : ℕ → ℝ → G}

variable (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    {d : ℝ → ℝ} (hd : Measurable d) (he : ∀ i w, g.obs i w = d (s.obs i w))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hF : ∀ n, Measurable (F n))
    (hZ : TendstoInDistribution (rows s F) atTop id (fun _ ↦ P) T)
    (hosc : ∀ (K : ℕ) (B : ℕ → Set ℝ), (∀ n, MeasurableSet (B n)) →
      (∀ n, B n = d ⁻¹' Iic ((K:ℝ)/scale 1 (1/t) n)) →
      Tendsto (fun n : ℕ ↦ (n:ℝ) * unitLaw.real (B n)) atTop (𝓝 ((K:ℝ)^(1/t))) →
      ∀ M : StrongDual ℝ G, Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in B n,
        ‖phase (M (F n x)) - ∫ y, phase (M (F n y)) ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0))
include hd he ht hr hF hZ hosc

private theorem cut_score (v : Fin m → ℝ) (k : ℕ) :
    TendstoInDistribution (fun n w ↦ (cutRecord 1 (1 / t) g v k n w, rows s F n w))
      atTop (fun z : PoissonSpace × G ↦ (cutLimit (1 / t) v k z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod T) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  let M := 2 ^ k
  have hM : 0 < M := by unfold M; positivity
  have hl := gap_edge ht' hr
  have ha := Edge.Pair.window_mass s g hd he hl hM
  have hx := mapped (marks_law hl (gap_density ht' hr) ((one_lt_div ht'.1).mpr ht.2)
    g M (features_measurable v))
  have eq1 := arow_eq s g (d := d) he (1 / t) M v
  rw [← eq1] at hx
  have hj := rare_two s (arow_meas hd (1 / t) M v) hF
    (fun n ↦ measurableSet_Iic.preimage hd) (arow_zero hl d M v)
    (hosc M _ (fun _ ↦ measurableSet_Iic.preimage hd) (fun _ ↦ rfl) ha) hx hZ
  rw [eq1] at hj
  have hL := decode_cont (1 / t) M v
  have hh := hj.continuous_comp (hL.prodMap (continuous_id (X := G)))
  refine ⟨hh.forall_aemeasurable,
    ((cut_measurable (1 / t) v k).comp measurable_fst |>.prodMk measurable_snd).aemeasurable, ?_⟩
  have hlim := hh.tendsto
  have hm := marked_measurable (1 / t) M (features_measurable v)
  have eq : Measure.map (Prod.map (decode (1 / t) M v) (id : G → G) ∘ id)
      (((poissonLaw (1 / t)).map (marked (1 / t) M (features v))).prod T) =
      Measure.map (fun z : PoissonSpace × G ↦ (cutLimit (1 / t) v k z.1, z.2))
        ((poissonLaw (1 / t)).prod T) := by
    rw [Function.comp_id, ← Measure.map_prod_map _ _ hL.measurable measurable_id,
      Measure.map_map hL.measurable hm]
    exact Measure.map_prod_map _ _ (cut_measurable _ _ _) measurable_id
  simp only [eq] at hlim
  exact hlim

theorem record_rows (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦ (sampleRecord 1 (1 / t) g v n w, rows s F n w))
      atTop (fun z : PoissonSpace × G ↦ (limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod T) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have a := exponent ht
  have h := approx_record (gap_edge ht' hr) (gap_density ht' hr) a.1 a.2 g v
  have hc := cut_score s g hd he ht hr hF hZ hosc v
  have hm n := (sample_measurable 1 (1 / t) g v n).prodMk (hZ.forall_aemeasurable n)
  apply (h.pair (Edge.WindowApprox.same P (rows s F))).transfer hm hc
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hc k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hc k).aemeasurable_limit.aestronglyMeasurable)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (cut_tendsto a.1 a.2 v)] with w hw
  exact hw.prodMk_nhds (tendsto_const_nhds (x := w.2))

end
section
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {m : ℕ}
  {G : Type*} [NormedAddCommGroup G] [InnerProductSpace ℝ G] [FiniteDimensional ℝ G]
  [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
  {S : ℝ → G}

variable (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    {d : ℝ → ℝ} (hd : Measurable d) (he : ∀ i w, g.obs i w = d (s.obs i w))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hS : Measurable S) (h2 : MemLp S 2 unitLaw)
    (hZ : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) T)
include hd he ht hr hS h2 hZ

theorem record_score (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦ (sampleRecord 1 (1 / t) g v n w, normalizedScore s S n w))
      atTop (fun z : PoissonSpace × G ↦ (limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod T) := by
  let F (n : ℕ) (x : ℝ) := (Real.sqrt n)⁻¹ • S x
  have heq : normalizedScore s S = rows s F := by
    funext n w
    simp only [normalizedScore,rows,F,Finset.smul_sum]
  rw [heq] at hZ ⊢
  refine record_rows (F:=F) s g hd he ht hr (fun n ↦ hS.const_smul _) hZ ?_ v
  intro K B _ _ ha M
  obtain ⟨u,rfl⟩ := (InnerProductSpace.toDual ℝ G).surjective M
  have e (n : ℕ) (x : ℝ) :
      phase ((InnerProductSpace.toDual ℝ G u) (F n x)) = Threshold.scoreChar u S n x := by
    rw [InnerProductSpace.toDual_apply_apply,real_inner_comm]
    unfold phase F Threshold.scoreChar
    rw [real_inner_smul_left,mul_comm]
  simp_rw [e]
  exact scoreChar_oscillation hS h2 ha u

end
end Asymptotics.FKMLMixed
