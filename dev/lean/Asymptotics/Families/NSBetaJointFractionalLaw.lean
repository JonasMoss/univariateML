module

public import Asymptotics.Edge.FractionalPair
public import Asymptotics.Families.NSBetaFractionalClearance
public import Asymptotics.Threshold.Joint
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.PoissonWindow

set_option linter.style.header false

/-!
# Independent oracle roots at two fractional beta endpoints

Both scalar width estimators use the same observations, in opposite
orientations. Their joint limit is the product of two Poisson root laws.

## Deviations

The shape parameters are known, both strictly between one and two.
The scalar oracles fix the opposite endpoint at its true value.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NSBetaEdge
open Endpoint Edge.Pair
open NSBetaFractionalClearance (rate)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem width_event
    {a b : ℝ} (ha : 1 < a) (hb : 0 < b) (sample : IIDSample P (betaMeasure a b))
    (r : ℕ → ℝ) (v : ℝ) {n : ℕ} (hn : 0 < n) (hr : 0 < r n) (hv : 0 < r n + v) :
    (widthStatistic sample r n ⁻¹' Ioi v) =ᵐ[P]
      {w | ¬ Edge.feasible (r n) n (fun i ↦ sample.obs i w) v ∨
        ((a+b-1)*(n:ℝ)/(r n + v)-(a+b-1)*(n:ℝ)/r n) <
          Edge.score (betaMeasure a b) a (r n) n (fun i ↦ sample.obs i w) v} := by
  filter_upwards [sample_lt_one sample] with w hw
  have h := widthFit_crossing hn ha hb hr (fun i : Fin n ↦ sample.obs i w) (fun i ↦ hw i) v hv
  simp only [mem_preimage,mem_Ioi,widthStatistic]
  rw [h]
  unfold Edge.feasible Edge.score
  rw [Finset.sum_fin_eq_sum_range]
  have hs : (∑ i ∈ Finset.range n, if h : i<n then (r n*sample.obs (⟨i,h⟩ : Fin n) w+v)⁻¹ else 0) =
      ∑ i ∈ Finset.range n, (r n*sample.obs i w+v)⁻¹ := by
    apply Finset.sum_congr rfl
    intro i hi
    rw [dite_eq_left (Finset.mem_range.mp hi)]
  rw [hs]
  have hmean : (a-1)*(n:ℝ)/r n*(∫ x, x⁻¹ ∂betaMeasure a b) =
      (a+b-1)*(n:ℝ)/r n := by
    rw [show (a-1)*(n:ℝ)/r n*(∫ x, x⁻¹ ∂betaMeasure a b) =
      ((a-1)*(∫ x, x⁻¹ ∂betaMeasure a b))*(n:ℝ)/r n by ring, inverse_mean ha hb]
  rw [hmean]
  have he : (∀ i : Fin n, 0 < r n*sample.obs i w+v) ↔
      ∀ i<n, 0 < r n*sample.obs i w+v :=
    ⟨fun h i hi ↦ h ⟨i,hi⟩,fun h i ↦ h i i.isLt⟩
  rw [he]
  exact or_congr Iff.rfl ⟨fun h ↦ by linarith,fun h ↦ by linarith⟩

private theorem root_tail {a : ℝ} (ha : 1 < a) (ha2 : a < 2) (u : ℝ) :
    ((poissonLaw a).map (poissonRoot a)).real (Ioi u) =
      (poissonLaw a).real (poissonThresholdCrossing a u 0) := by
  rw [Measure.real,Measure.map_apply (measurable_poissonRoot _) measurableSet_Ioi,← Measure.real]
  apply measureReal_congr
  filter_upwards [poisson_path_limit ha ha2] with w hw
  exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1

omit [IsProbabilityMeasure P] in
private theorem bracket {a b : ℝ} (ha : 1 < a) (ha2 : a < 2) (hb : 0 < b)
    (s : IIDSample P (betaMeasure a b)) (v : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop,
      crossing (coefficient a b/a) a s v ε n ≤ᵐ[P] widthStatistic s (rate a b) n ⁻¹' Ioi v ∧
      widthStatistic s (rate a b) n ⁻¹' Ioi v ≤ᵐ[P] crossing (coefficient a b/a) a s v (-ε) n := by
  let r := rate a b
  have he := edge (zero_lt_one.trans ha) hb
  have hr := Edge.scale_tendsto he.1
  let D (n : ℕ) := (a+b-1)*(n:ℝ)/(r n + v)-(a+b-1)*(n:ℝ)/r n
  have hD : Tendsto D atTop (𝓝 0) := by
    simpa [D,r,rate,neg_sub] using
      (drift_negligible hr (rate_negligible he.1 ha2) (a+b-1) v).neg
  filter_upwards [hr.eventually (eventually_gt_atTop (|v|+1)), eventually_gt_atTop (0:ℕ),
    hD.eventually (Ioo_mem_nhds (neg_lt_zero.mpr hε) hε)] with n hrn hn hdn
  have hpos : 0 < r n := Edge.scale_pos he.1 hn
  change |v|+1 < r n at hrn
  have hv : 0 < r n + v := by linarith [neg_abs_le v]
  have hw := width_event ha hb s r v hn hpos hv
  constructor
  · filter_upwards [hw] with w h
    intro hw
    apply h.mpr
    exact hw.elim Or.inl (fun x ↦ Or.inr (hdn.2.trans x))
  · filter_upwards [hw] with w h
    intro hw
    exact (h.mp hw).elim Or.inl (fun x ↦ Or.inr (hdn.1.trans x))

theorem fractional_width_pair_limit {a b : ℝ}
    (ha : 1 < a) (ha2 : a < 2) (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure a b)) (t : IIDSample P (betaMeasure b a))
    (ht : ∀ i w, t.obs i w = 1 - s.obs i w) :
    let := poissonLaw_probability a
    let := poissonLaw_probability b
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot a).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw a))
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot b).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw b))
    TendstoInDistribution (fun n w ↦
      (widthStatistic s (rate a b) n w, widthStatistic t (rate b a) n w))
      atTop id (fun _ ↦ P)
      (((poissonLaw a).map (poissonRoot a)).prod ((poissonLaw b).map (poissonRoot b))) := by
  intro hQ hR hL hK
  have ha' := zero_lt_one.trans ha
  have hb' := zero_lt_one.trans hb
  let := isProbabilityMeasureBeta ha' hb'
  let := isProbabilityMeasureBeta hb' ha'
  apply Threshold.distribution_of_joint_tails fun n ↦
    (widthStatistic_measurable s _ n).prodMk (widthStatistic_measurable t _ n)
  intro u v
  rw [Measure.real,Measure.prod_prod,ENNReal.toReal_mul,← Measure.real,← Measure.real,
    root_tail ha ha2,root_tail hb hb2]
  let L (x : ℝ) := (poissonLaw a).real (poissonThresholdCrossing a u x) *
    (poissonLaw b).real (poissonThresholdCrossing b v x)
  have hi (x : ℝ) := fractional_crossing_pair s s t (d:=id) (e:=fun x : ℝ ↦ 1-x)
    measurable_id (by fun_prop) (fun _ _ ↦ rfl) ht (w:=1) zero_lt_one (fun x ↦ by simp)
    (edge ha' hb').1 (edge ha' hb').2 ha ha2 (edge hb' ha').1 (edge hb' ha').2 hb hb2 u v x x
  have hc {x : ℕ → ℝ} (hx : Tendsto x atTop (𝓝 0)) :
      Tendsto (fun n ↦ L (x n)) atTop (𝓝 (L 0)) :=
    (poissonThresholdCrossing_zero_continuous ha ha2 u hx).mul
      (poissonThresholdCrossing_zero_continuous hb hb2 v hx)
  let e (k : ℕ) : ℝ := 1 / ((k:ℝ)+1)
  have he : Tendsto e atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have he' (k : ℕ) : 0 < e k := by dsimp [e]; positivity
  apply tendsto_order.mpr
  constructor
  · intro z hz
    obtain ⟨k,hk⟩ := ((hc he).eventually (lt_mem_nhds hz)).exists
    filter_upwards [(hi (e k)).eventually (lt_mem_nhds hk),
      bracket ha ha2 hb' s u (he' k), bracket hb hb2 ha' t v (he' k)] with n hn h₁ h₂
    apply hn.trans_le
    apply measureReal_mono_ae'
    filter_upwards [h₁.1,h₂.1] with w hw hw'
    exact fun h ↦ ⟨hw h.1,hw' h.2⟩
  · intro z hz
    obtain ⟨k,hk⟩ :=
      ((hc (x:=fun k ↦ -e k) (by simpa using he.neg)).eventually (gt_mem_nhds hz)).exists
    filter_upwards [(hi (-e k)).eventually (gt_mem_nhds hk),
      bracket ha ha2 hb' s u (he' k), bracket hb hb2 ha' t v (he' k)] with n hn h₁ h₂
    apply lt_of_le_of_lt _ hn
    apply measureReal_mono_ae'
    filter_upwards [h₁.2,h₂.2] with w hw hw'
    exact fun h ↦ ⟨hw h.1,hw' h.2⟩

end Asymptotics.NSBetaEdge

end
