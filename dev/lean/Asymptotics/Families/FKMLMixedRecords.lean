module

public import Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Edge.FractionalPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A single fractional FKML endpoint and a central score

## Deviations
Issue #114. The score CLT is an input. These are joint finite-dimensional
likelihood records, before transfer to a fitted endpoint.
-/

@[expose] public section
noncomputable section
open Filter Set MeasureTheory ProbabilityTheory Topology
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Window
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint.Marks
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {m : ℕ}
  {G : Type*} [NormedAddCommGroup G] [InnerProductSpace ℝ G] [FiniteDimensional ℝ G]
  [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
  {S : ℝ → G}

section
variable (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    {d : ℝ → ℝ} (hd : Measurable d) (he : ∀ i w, g.obs i w = d (s.obs i w))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hS : Measurable S) (h2 : MemLp S 2 unitLaw)
    (hZ : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) T)
include hd he ht hr hS h2 hZ

private theorem cut_score (v : Fin m → ℝ) (k : ℕ) :
    TendstoInDistribution (fun n w ↦ (cutRecord 1 (1 / t) g v k n w, normalizedScore s S n w))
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
  have hj := add_score s (arow_meas hd (1 / t) M v)
    (fun n ↦ measurableSet_Iic.preimage hd) (arow_zero hl d M v) ha hx hS h2 hZ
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

theorem record_score (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦ (sampleRecord 1 (1 / t) g v n w, normalizedScore s S n w))
      atTop (fun z : PoissonSpace × G ↦ (limitRecord (1 / t) v z.1, z.2))
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod T) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have a := exponent ht
  have h := approx_record (gap_edge ht' hr) (gap_density ht' hr) a.1 a.2 g v
  have hc := cut_score s g hd he ht hr hS h2 hZ v
  have hm n := (sample_measurable 1 (1 / t) g v n).prodMk (hZ.forall_aemeasurable n)
  apply (h.pair (Edge.WindowApprox.same P (normalizedScore s S))).transfer hm hc
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hc k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hc k).aemeasurable_limit.aestronglyMeasurable)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (cut_tendsto a.1 a.2 v)] with w hw
  exact hw.prodMk_nhds (tendsto_const_nhds (x := w.2))

end
end Asymptotics.FKMLMixed
