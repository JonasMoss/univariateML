module

public import Asymptotics.Families.BurrModel
public import Asymptotics.Threshold.Exponential
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.BurrParetoEdge
noncomputable section

local notation "sp" => UnivariateML.BurrHeld.softplus

/-- The smooth width and log-tail shape are independent coordinates in
the positive Burr domain. -/
def chart (a b w : ℝ) : Burr.Chart := (a*w,w⁻¹,b)

theorem chart_mem {a b w : ℝ} (ha : 0<a) (hw : 0<w) :
    chart a b w ∈ Burr.domain := ⟨mul_pos ha hw, inv_pos.mpr hw,mem_univ _⟩

theorem logDensity_eq {a b w : ℝ} (ha : 0<a) (hw : 0<w) (y : ℝ) :
    Burr.logDensity y (chart a b w) =
      log a-a*(y-b)-(1+a*w)*sp ((b-y)/w) := by
  unfold Burr.logDensity Burr.z chart
  change log (a*w)+log w⁻¹+w⁻¹*(y-b)-(a*w+1)*sp (w⁻¹*(y-b))=_
  rw [log_mul ha.ne' hw.ne',log_inv,
    show (b-y)/w = -(w⁻¹*(y-b)) by ring,
    Burr.softplus_shift]
  field_simp
  ring

/-- Exact finite-sample endpoint criterion at unit Pareto truth.
The shape score is not assumed independent of the endpoint observations. -/
theorem likelihood_increment {n : ℕ} (hn : 0<n) (y : Fin n → ℝ)
    {a v : ℝ} (ha : 0<a) (hv : 0<v) (t : ℝ) :
    (∑ i, (Burr.logDensity (y i) (chart a (t/n) (v/n))+y i)) =
      (n:ℝ)*log a-(a-1)*(∑ i,y i)+a*t-
        (1+a*v/n)*(∑ i,sp ((t-(n:ℝ)*y i)/v)) := by
  have hn' : (0:ℝ)<n := by exact_mod_cast hn
  have he (i : Fin n) : (t/(n:ℝ)-y i)/(v/n) = (t-(n:ℝ)*y i)/v := by
    field_simp
  simp_rw [logDensity_eq ha (div_pos hv hn'),he]
  have h (i : Fin n) : log a-a*(y i-t/n)-(1+a*(v/n))*sp ((t-n*y i)/v)+y i =
      log a-(a-1)*y i+a*t/n-(1+a*v/n)*sp ((t-n*y i)/v) := by ring
  simp_rw [h,Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum]
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  field_simp

theorem softplus_nonneg (x : ℝ) : 0≤sp x := by
  unfold UnivariateML.BurrHeld.softplus
  exact Real.log_nonneg (by linarith [exp_pos x])

theorem softplus_ge (x : ℝ) : x≤sp x := by
  unfold UnivariateML.BurrHeld.softplus
  calc
    x = log (exp x) := (log_exp x).symm
    _ ≤ _ := log_le_log (exp_pos _) (by linarith)

theorem edgeCriterion_le_first {ι : Type*} [Fintype ι] (z : ι→ℝ) (j : ι)
    {v : ℝ} (hv : 0<v) (hv1 : v≤1) (t : ℝ) :
    t-(∑ i,sp ((t-z i)/v)) ≤ z j := by
  classical
  have hs : sp ((t-z j)/v) ≤ ∑ i,sp ((t-z i)/v) :=
    Finset.single_le_sum (f:=fun i ↦ sp ((t-z i)/v)) (fun i _ ↦ softplus_nonneg _) (Finset.mem_univ j)
  by_cases ht : t≤z j
  · linarith [softplus_nonneg ((t-z j)/v)]
  · have h : t-z j ≤ (t-z j)/v := by
      apply (le_div_iff₀ hv).mpr
      nlinarith [mul_nonneg (sub_nonneg.mpr hv1) (sub_nonneg.mpr (le_of_not_ge ht))]
    linarith [softplus_ge ((t-z j)/v)]

/-- The sharp Pareto submodel on logged observations has the usual independent
endpoint and log-tail-shape limit. This does not assert localization of the
soft-width Burr optimizer. -/
theorem sharp_null_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    (s : IIDSample P (expMeasure a)) :
    let := isProbabilityMeasure_expMeasure ha
    TendstoInDistribution
      (fun (n:ℕ) ω ↦ ((n:ℝ)*Threshold.sampleMin s n ω,
        rootNError (Threshold.exponentialShape s) a n ω))
      atTop id (fun _ ↦ P) ((expMeasure a).prod (gaussianReal 0 (a^2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure ha
  let : NullSingletonClass (expMeasure a) := Threshold.exp_nullSingleton
  let : NullSingletonClass (gaussianReal 0 (a^2).toNNReal) :=
    nullSingletonClass_gaussianReal (ne_of_gt (Real.toNNReal_pos.mpr (sq_pos_of_pos ha)))
  apply Threshold.joint_of_independent (Threshold.exponential_min_limit ha s)
    (Threshold.exponential_shape_limit ha s)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact (Threshold.exponential_indep_min_shape ha s hn).comp
    (φ:=fun y ↦ (n:ℝ)*y) (ψ:=id) (by fun_prop) measurable_id

end
end Asymptotics.BurrParetoEdge
end
