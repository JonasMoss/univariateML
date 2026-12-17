module

public import Asymptotics.Families.EMGNormalJointSelector
import all Asymptotics.Families.EMGRegular

set_option linter.style.header false

/-! # Every optimal EMG choice satisfies the local comparison

## Deviations

Use standardized observations. The event on which the comparison holds
depends on the size of the fixed neighborhood, but is simultaneous over
all optimizers represented by a normal or a finite EMG fit.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalJoint
open Face NormalFaceFit EMGNormalChart EMGNormalSample EMGNormalDecision EMGRegular
open LeftEMGEdgeFull (Model feasible likelihood)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {n : ℕ} {x : Fin n → ℝ} {p : Point}
local notation "N" => gaussianReal 0 1

theorem unique_par {m s t a v u : ℝ} (hs : 0 < s) (ht : 0 < t) (ht' : t < 1)
    (hv : 0 < v) (hu : 0 < u) (hu' : u < 1) (he : par m s t = par a v u) :
    m = a ∧ s = v ∧ t = u := by
  have h0 : m - s*t = a - v*u := congrArg (fun z : Parameter ↦ z 0) he
  have h1 : s * √(1-t^2) = v * √(1-u^2) := congrArg (fun z : Parameter ↦ z 1) he
  have h2 : (s*t)⁻¹ = (v*u)⁻¹ := congrArg (fun z : Parameter ↦ z 2) he
  rw [inv_inj] at h2
  have he2 := congrArg (fun z : ℝ ↦ z^2) h1
  simp only [mul_pow, sq_sqrt (show 0 ≤ 1-t^2 by nlinarith),
    sq_sqrt (show 0 ≤ 1-u^2 by nlinarith)] at he2
  have hsq : s^2 = v^2 := by nlinarith only [he2, congrArg (fun z : ℝ ↦ z^2) h2]
  have hsv : s = v := by nlinarith
  rw [← hsv] at h2 h0
  exact ⟨by linarith, hsv, mul_left_cancel₀ hs.ne' h2⟩

theorem exact_normal (hr : Regular x) {m s : ℝ} (hs : 0 < s)
    (h : best x (first x) ≤ normal x m s) :
    m = first x ∧ s = scale x (first x) := by
  have h' := (sub_nonneg.mpr h).trans (loss (m := m) (Or.inl rfl) hr.1 hr.2.1 hs)
  have h'' := (le_div_iff₀ (by positivity : (0 : ℝ) < 2*s^2)).mp h'
  constructor <;> nlinarith [sq_nonneg (m-first x),sq_nonneg (s-scale x (first x))]

theorem optimal (s : IIDSample P N) (δ : ℝ) (hδ : 0 < δ) (hd : δ ≤ 1 / 16) :
    ∀ᶠ w in highProbability P, let x := data s w.1 w.2;
      ∀ p, Global x p → Optimal x (first x) (score x) (gain x) δ p := by
  obtain ⟨G,hG,hg⟩ := confine s hδ
  have hu : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := hG
  filter_upwards [regular s,hu] with w hr hw
  intro x p hp
  obtain ⟨⟨hs,ht,ht1⟩,hn,hmax⟩ := hp
  have hbest : best x (first x) ≤ adjusted x (decode p) := by
    unfold best
    rw [← gaussian hn x _ hr.1]
    exact (order hn x _ _).mpr (hmax hr.1)
  have hfin (q : Parameter) (hq : q ∈ domain) :
      finite x q ≤ adjusted x (decode p) :=
    (order hn x (.smooth q) _).mpr (hmax hq)
  by_cases ht0 : p.2.2 = 0
  · rw [decode, ite_eq_left ht0,gaussian hn x _ hs] at hbest hfin
    obtain ⟨he,hv⟩ := exact_normal hr hs hbest
    have hz : √(w.1:ℝ) * score x ≤ 0 := by
      by_contra! h
      obtain ⟨v,⟨q,hq,rfl⟩,hlt⟩ := hr.2.2.2 h
      exact hlt.not_ge ((hfin q hq).trans (normal_le_best hr _ hs))
    exact ⟨iff_of_true ht0 hz, Or.inl (Prod.ext he (Prod.ext hv ht0))⟩
  have ht' := lt_of_le_of_ne ht (Ne.symm ht0)
  have hp' := par_mem p.1 hs ht' ht1
  rw [decode,ite_eq_right ht0,smooth] at hbest hfin
  have hz : ¬ √(w.1:ℝ) * score x ≤ 0 := fun h ↦
    (hr.2.2.1 h _ ⟨_,hp',rfl⟩).not_ge hbest
  obtain ⟨m,u,t,hm,hu,hu0,ht0',htd,ht1',he⟩ := hg _ _ hw hn _ hp'
    ((normal_le_best hr 0 one_pos).trans hbest)
  obtain ⟨rfl,rfl,rfl⟩ := unique_par hs ht' ht1 hu0 ht0' ht1' he
  refine ⟨iff_of_false ht0 hz,Or.inr ⟨Or.inl rfl,hm,hu,ht',htd,?_,?_⟩⟩
  · rw [identity hn x _ hs ht' ht1] at hbest
    unfold best at hbest
    unfold excess
    linarith
  intro t ht htδ
  have h1 : t < 1 := by linarith
  have h := hfin _ (par_mem (first x) hr.1 ht h1)
  rw [identity hn x _ hr.1 ht h1,identity hn x _ hs ht' ht1] at h
  unfold excess
  linarith

noncomputable def summarize (x : Fin n → ℝ) (p : Point) :=
  report x (first x) (gain x) 3 p

theorem measurable_summary (n : ℕ) :
    Measurable (Function.uncurry (summarize (n := n))) := by
  have hm : Measurable (fun x : (Fin n → ℝ) × Point ↦
      gain x.1 x.2.1 x.2.2.1 x.2.2.2) := by
    have hc := UnivariateML.SkewLSGaussian.cdf_continuous.measurable
    unfold gain LeftEMGNormalConfine.truthLog EMGRegular.logDensity EMGRegular.density
    unfold UnivariateML.SkewLSEMG.density LeftEMGNormalMgf.matched
    simp only [LeftEMGNormalMgf.par, WithLp.ofLp_toLp, Matrix.cons_val_zero,
      Matrix.cons_val_one]
    fun_prop
  have hE : Measurable (fun x : (Fin n → ℝ) × Point ↦
      excess x.1 (first x.1) (gain x.1) x.2.1 x.2.2.1 x.2.2.2) := by
    unfold excess
    apply Measurable.add _ hm
    unfold normal NormalFaceFit.scale second first
    fun_prop
  have hzero : MeasurableSet {x : (Fin n → ℝ) × Point | x.2.2.2 = 0} :=
    measurableSet_eq_fun (by fun_prop) measurable_const
  have hG : Measurable (fun x : (Fin n → ℝ) × Point ↦ if x.2.2.2 = 0 then 0
      else excess x.1 (first x.1) (gain x.1) x.2.1 x.2.2.1 x.2.2.2) :=
    Measurable.ite hzero measurable_const hE
  have hI : Measurable (fun x : (Fin n → ℝ) × Point ↦
      if x.2.2.2 = 0 then (1:ℝ) else 0) :=
    Measurable.ite hzero measurable_const measurable_const
  unfold Function.uncurry summarize report
  exact Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop)
    (Measurable.prodMk (by fun_prop) (hI.prodMk (measurable_const.mul hG))))

noncomputable def stats (s : IIDSample P N) (m : EstimatorSequence Ω Point)
    (n : ℕ) (ω : Ω) := summarize (data s n ω) (m.estimate n ω)

omit [IsProbabilityMeasure P] in
theorem measurable_stats (s : IIDSample P N) (m : EstimatorSequence Ω Point) (n : ℕ) :
    AEMeasurable (stats s m n) P :=
  (measurable_summary n).comp_aemeasurable
    ((data_ae s n).prodMk (m.measurable_estimate n).aemeasurable)

end Asymptotics.EMGNormalJoint
