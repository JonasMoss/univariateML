module

public import Asymptotics.Families.BurrParetoTail
public import Asymptotics.Families.PowerLayerExperiment
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Disc2BurrParetoWidth
local notation "sp" => UnivariateML.BurrHeld.softplus

/-- Softplus at a shifted observation dominates the product of the
unshifted softplus and the exponential contact mark. -/
theorem softplus_mark_lower (t z : ℝ) (hz : 0≤z) :
    exp (-z)*sp t≤sp (t-z) := by
  have h := strictConcaveOn_log_Ioi.concaveOn.2
    (show 1+exp t∈Ioi (0:ℝ) by change 0<1+exp t; positivity) (show (1:ℝ)∈Ioi 0 by norm_num [mem_Ioi])
    (exp_pos (-z)).le (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr hz)))
    (show exp (-z)+(1-exp (-z))=1 by ring)
  have he : exp (-z)*(1+exp t)+(1-exp (-z))*1=1+exp (t-z) := by
    rw [show t-z=t+(-z) by ring,exp_add]
    ring
  simp only [smul_eq_mul,log_one,mul_zero,add_zero,he] at h
  exact h

theorem softplus_extra {t : ℝ} (ht : t≤6) :
    t+sp (-6)≤sp t := by
  have h : sp (-6)≤sp (-t) := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_le_log (by positivity) (by linarith [exp_le_exp.mpr (neg_le_neg ht)])
  rw [Burr.softplus_shift t] at h
  linarith

theorem extra_pos : 0<sp (-6) := by
  unfold UnivariateML.BurrHeld.softplus
  exact log_pos (by linarith [exp_pos (-6:ℝ)])

/-- Uniform deterministic two-statistic exclusion in a small-width
Pareto collar. It uses a near-edge count to bound endpoint/width,
then the softplus contact sum to beat every candidate at that width.
The probabilistic uniform collar entry is a separate step. -/
theorem width_excluded {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    (hd : ∀ i,0≤d i) {A w b ρ : ℝ} (hA : 0<A) (hw : 0<w)
    (hρ : 0<ρ) (hρ1 : ρ≤1) (hρgap : 6<ρ*(6+sp (-6)))
    (hcount : (3/2)*(n:ℝ)*A*w≤((Finset.univ.filter (fun i ↦ d i≤2*w)).card:ℝ))
    (hmark : ρ*(n:ℝ)*A*w≤∑ i, exp (-d i/w)) :
    (n:ℝ)*A*b-(1+A*w)*(∑ i,sp ((b-d i)/w))<0 := by
  classical
  let t := b/w
  let T := (n:ℝ)*A*w
  let S := ∑ i,sp ((b-d i)/w)
  have hT : 0<T := by unfold T; positivity
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ BurrParetoEdge.softplus_nonneg _)
  have hTS : (n:ℝ)*A*b=T*t := by unfold T t; field_simp
  by_contra! hc
  have ht : T*t≥S := by
    have h1 := mul_nonneg (mul_pos hA hw).le hS
    change 0≤(n:ℝ)*A*b-(1+A*w)*S at hc
    rw [hTS] at hc
    nlinarith
  have ht0 : 0≤t := nonneg_of_mul_nonneg_right (hS.trans ht) hT
  have ht6 : t≤6 := by
    by_contra! h
    let C := Finset.univ.filter (fun i ↦ d i≤2*w)
    have hC (i : Fin n) (hi : i∈C) : t-2≤sp ((b-d i)/w) := by
      have hi' := (Finset.mem_filter.mp hi).2
      have hh : t-2≤(b-d i)/w := by
        unfold t
        rw [sub_div]
        have := (div_le_iff₀ hw).mpr (show d i≤2*w from hi')
        linarith
      exact hh.trans (BurrParetoEdge.softplus_ge _)
    have hh : (C.card:ℝ)*(t-2)≤S := by
      calc
        _ = ∑ _∈C,(t-2) := by simp [nsmul_eq_mul]; ring
        _ ≤ ∑ i∈C,sp ((b-d i)/w) := Finset.sum_le_sum hC
        _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun _ _ _ ↦ BurrParetoEdge.softplus_nonneg _)
    have hc' : (3/2)*T≤C.card := by unfold C T; linarith
    have H := mul_le_mul_of_nonneg_right hc' (show 0≤t-2 by linarith)
    nlinarith [mul_pos hT (show 0<t-6 by linarith)]
  have hpoint (i : Fin n) : exp (-d i/w)*sp t≤sp ((b-d i)/w) := by
    have h := softplus_mark_lower t (d i/w) (div_nonneg (hd i) hw.le)
    have he : t-d i/w=(b-d i)/w := by unfold t; ring
    rw [he,← neg_div] at h
    exact h
  have hmarks : (∑ i,exp (-d i/w))*sp t≤S := by
    rw [Finset.sum_mul]
    exact Finset.sum_le_sum (fun i _ ↦ hpoint i)
  have hmark' : ρ*T≤∑ i,exp (-d i/w) := by unfold T; linarith
  have H := mul_le_mul_of_nonneg_right hmark' (BurrParetoEdge.softplus_nonneg t)
  have hplus := softplus_extra ht6
  have hgap : t<ρ*(t+sp (-6)) := by
    have hh := mul_nonneg (sub_nonneg.mpr hρ1) (sub_nonneg.mpr ht6)
    nlinarith
  have hgap' := mul_lt_mul_of_pos_right hgap hT
  have hh := mul_le_mul_of_nonneg_left hplus (show 0≤ρ*T by positivity)
  nlinarith only [ht,hmarks,H,hgap',hh]

/-- Compact-window softplus shot-noise Laplace formula at a Pareto truth. -/
theorem softplus_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a v t l : ℝ} (ha : 0<a) (hv : 0<v) (hl : 0≤l)
    (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,l*sp ((t-(n:ℝ)*s.obs i ω)/v))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator
        (fun z ↦ 1-exp (-(l*sp ((t-z)/v)))) z)))) := by
  apply PowerLayerExperiment.laplace_functional ha s (fun z ↦ l*sp ((t-z)/v))
  · unfold UnivariateML.BurrHeld.softplus
    fun_prop
  · intro z
    exact mul_nonneg hl (BurrParetoEdge.softplus_nonneg _)
  · rw [integrable_indicator_iff measurableSet_Ici]
    have he : IntegrableOn (fun z : ℝ ↦ exp (-z/v)) (Ici 0) := by
      rw [integrableOn_Ici_iff_integrableOn_Ioi]
      convert integrableOn_exp_mul_Ioi (a := -v⁻¹) (neg_lt_zero.mpr (inv_pos.mpr hv)) 0 using 1
      ext x
      congr 1
      ring
    apply ((he.const_mul (l*exp (t/v))).mono' ?_ ?_)
    · unfold UnivariateML.BurrHeld.softplus
      exact (by fun_prop : Measurable (fun z : ℝ ↦ l*log (1+exp ((t-z)/v)))).aestronglyMeasurable
    · apply ae_of_all
      intro z
      rw [Real.norm_of_nonneg (mul_nonneg hl (BurrParetoEdge.softplus_nonneg _))]
      calc
        _ ≤ l*exp ((t-z)/v) := mul_le_mul_of_nonneg_left (BurrParetoEdge.softplus_le_exp _) hl
        _ = _ := by rw [show (t-z)/v=t/v+(-z/v) by ring,exp_add]; ring

#print axioms width_excluded
#print axioms softplus_laplace

end Asymptotics.Disc2BurrParetoWidth
end
