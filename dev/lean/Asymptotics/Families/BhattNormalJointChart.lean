module

public import Asymptotics.Families.BhattNormalWin
public import Asymptotics.Families.NormalFaceReport
import all Asymptotics.Families.Supp3BhattVarianceChart
import all Asymptotics.Families.BhattNormalWin
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # Recovering the Bhattacharjee chart from any global fit

The physical parameters are the half-width, mean and Gaussian SD.
The chart uses the mean, total SD and half-width relative to the Gaussian
SD. A normal winner has exactly the fitted normal coordinates, whereas
every other winner must dominate the trials at those nuisance coordinates.

## Deviations

The data are standardized at the true normal law. The total SD formula
in the chart is used only on the positive Gaussian SD branch, which has
probability tending to one. The mean is either free or held at zero.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.BhattNormalJoint
open NormalFaceFit
open Bhatt (Param fitDomain fitLog)
open BhattNormalChart (criterion Physical)
open BhattNormalDecision (center criterion_eq)
open BhattMatchedEight (empirical gain)
open Supp3BhattVarianceChart (width)
open UnivariateML.SkewLSGaussian (cdf_continuous)

local notation "sc" => Supp3BhattVarianceChart.scale
local notation "N" => gaussianReal 0 1
variable {n : ℕ} {x : Fin n → ℝ} {q : Param} {held : Bool} {m s t δ : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def point (q : Param) : Point :=
  (q.2.1, q.2.2 / sc (q.1 / q.2.2), q.1 / q.2.2)

theorem point_inverse (m t : ℝ) (hs : 0 < s) :
    point (s * width t, m, s * sc t) = (m,s,t) := by
  have hc := Supp3BhattVarianceChart.scale_pos t
  unfold point
  dsimp only
  rw [mul_div_mul_left _ _ hs.ne',width,mul_div_cancel_right₀ _ hc.ne',
    mul_div_cancel_right₀ _ hc.ne']

theorem total_sq (hq : q ∈ fitDomain) : (point q).2.1 ^ 2 = q.2.2 ^ 2 + q.1 ^ 2 / 3 := by
  have hs := hq.2
  simp only [point,Supp3BhattVarianceChart.scale,div_inv_eq_mul,mul_pow,
    sq_sqrt (by positivity : 0 ≤ 1+(q.1/q.2.2)^2/3)]
  field_simp

private theorem normal_coordinates (hn : 0 < n) (hx : ∃ i j, x i ≠ x j)
    (hw : Physical held x (0, m, s)) :
    m = center held x ∧ s = scale x (center held x) := by
  let a := center held x
  have hs : 0 < s := hw.1.2
  have hv := BhattNormalChart.positive_variance held hn hx
  have ha : a = first x ∨ (a = 0 ∧ m = 0) := by
    cases held
    · exact Or.inl rfl
    · exact Or.inr ⟨rfl,hw.2.1 rfl⟩
  have hl := loss ha (sqrt_pos.mpr hv) (sq_sqrt hv.le) hs
  have hmax := BhattNormalChart.best_le hn hx hw
  rw [BhattNormalChart.normal hn hs] at hmax
  have hle := (le_div_iff₀ (by positivity : 0 < 2*s^2)).mp ((sub_nonneg.mpr hmax).trans hl)
  change 0 * _ ≤ -((m-a)^2+(s-scale x a)^2) at hle
  change m = a ∧ s = scale x a
  constructor <;> nlinarith [sq_nonneg (m-a),sq_nonneg (s-scale x a)]

private theorem optimal_of_chart (hn : 0 < n) (hx : ∃ i j, x i ≠ x j)
    (hw : Physical held x (s * width t, m, s * sc t))
    (hz : s * width t = 0 ↔ √(n : ℝ) * empirical x ≤ 0)
    (hm : |m| ≤ δ) (hs : 0 < s) (hs' : |s - 1| ≤ δ) (ht : 0 ≤ t) (ht' : t ≤ δ)
    (hd : δ ≤ 1 / 16) :
    Optimal x (center held x) (empirical x) (gain x) δ (point (s * width t, m, s * sc t)) := by
  have hc := Supp3BhattVarianceChart.scale_pos t
  rw [point_inverse _ _ hs]
  refine ⟨?_,?_⟩
  · change t = 0 ↔ _
    simpa only [width,mul_eq_zero,hs.ne',hc.ne',or_false,false_or] using hz
  rcases ht.eq_or_lt with h | h
  · left
    subst t
    rw [BhattNormalChart.width_zero,show sc 0 = 1 by simp [Supp3BhattVarianceChart.scale],
      mul_zero,mul_one] at hw
    obtain ⟨hm',hs''⟩ := normal_coordinates hn hx hw
    rw [hm',hs'']
  right
  have ha : center held x = first x ∨ (center held x = 0 ∧ m = 0) := by
    cases held
    · exact Or.inl rfl
    · exact Or.inr ⟨rfl,hw.2.1 rfl⟩
  refine ⟨ha,hm,hs',h,ht',?_,?_⟩
  · have hmax := BhattNormalChart.best_le hn hx hw
    rw [criterion_eq hn hs] at hmax
    unfold best at hmax
    dsimp only [excess]
    linarith
  · intro t₀ ht₀ ht₀'
    have hv : 0 < scale x (center held x) :=
      sqrt_pos.mpr (BhattNormalChart.positive_variance held hn hx)
    have hp := (BhattNormalChart.chart_mem (center held x) hv ht₀ (by linarith)).1
    have hmax := hw.2.2 _ hp (fun he ↦ by simp [center,he])
    rw [criterion_eq hn hs,criterion_eq hn hv] at hmax
    dsimp only [excess]
    linarith

noncomputable def output (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : Report :=
  let x := data sample n ω
  report x (center held x) (gain x) 4 (point (e.estimate n ω))

def Successful (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ BhattClosed.win held 0 (data sample n ω) (e.estimate n ω)})
    atTop (𝓝 0)

theorem optimal [IsProbabilityMeasure P] (sample : IIDSample P N) (held : Bool)
    (e : EstimatorSequence Ω Param) (he : Successful sample held e)
    (hδ : 0 < δ) (hd : δ ≤ 1 / 16) :
    ∀ᶠ w in Face.highProbability P, let x := data sample w.1 w.2;
      Optimal x (center held x) (empirical x) (gain x) δ (point (e.estimate w.1 w.2)) := by
  let : NullSingletonClass N := nullSingletonClass_gaussianReal (by norm_num)
  have hi : ∀ᶠ w in Face.highProbability P, Function.Injective fun i ↦ sample.obs i w.2 :=
    tendsto_const_nhds.congr' (Eventually.of_forall fun _ ↦
      (ae_iff.mp (Threshold.ae_injective_obs sample)).symm)
  obtain ⟨G,hG,hg⟩ := BhattNormalChart.all_maxima sample held
  obtain ⟨H,hH,hh⟩ := BhattNormalChart.confine sample hδ
  have h₁ : ∀ᶠ w in Face.highProbability P, w.2 ∈ G w.1 := hG
  have h₂ : ∀ᶠ w in Face.highProbability P, w.2 ∈ H w.1 := hH
  have h₃ : ∀ᶠ w in Face.highProbability P,
      BhattClosed.win held 0 (data sample w.1 w.2) (e.estimate w.1 w.2) := he
  filter_upwards [hi,h₁,h₂,h₃,Face.highProbability_atTop P (eventually_ge_atTop 2)]
    with w hw hi hg' he' hn
  let x := data sample w.1 w.2
  have hx : ∃ i j, x i ≠ x j := by
    refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
    exact fun h ↦ Nat.zero_ne_one (hw h)
  obtain ⟨hfit,hz,_⟩ := hg _ _ hi _ he'
  have hn' : 0 < w.1 := by omega
  have hlo := hfit.2.2 (0,0,1) ⟨le_rfl,one_pos⟩ (fun _ ↦ rfl)
  rw [BhattNormalChart.normal hn' one_pos] at hlo
  obtain ⟨m,s,t,hm,hs,hs',ht,ht',hp⟩ := hh _ _ hg' hn' _ hfit.1 hlo
  rw [hp] at hfit hz ⊢
  exact optimal_of_chart hn' hx hfit hz hm hs hs' ht ht' hd

theorem fitLog_measurable : Measurable (Function.uncurry fitLog) := by
  unfold Function.uncurry fitLog
  apply Measurable.log
  unfold Bhatt.fitDensity Bhatt.density
  apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
  · exact (Bhatt.phi_cont.measurable.comp (by fun_prop)).div (by fun_prop)
  exact ((cdf_continuous.measurable.comp (by fun_prop)).sub
    (cdf_continuous.measurable.comp (by fun_prop))).div (by fun_prop)

theorem output_measurable (sample : IIDSample P N) (held : Bool)
    (e : EstimatorSequence Ω Param) (n : ℕ) : AEMeasurable (output sample held e n) P := by
  let a (w : ((Fin n → ℝ) × Param)) := center held w.1
  let p (w : ((Fin n → ℝ) × Param)) := point w.2
  have ha : Measurable a := by
    cases held <;> simp only [a,center,first,Bool.false_eq_true,↓reduceIte] <;> fun_prop
  have hp : Measurable p := by unfold p point Supp3BhattVarianceChart.scale; fun_prop
  have hg : Measurable (fun w : ((Fin n → ℝ) × Param) ↦ gain w.1 (p w).1 (p w).2.1 (p w).2.2) := by
    have h (f : ((Fin n → ℝ) × Param) → Param) (hf : Measurable f) (i : Fin n) :
        Measurable (fun w : ((Fin n → ℝ) × Param) ↦ fitLog (w.1 i) (f w)) :=
      fitLog_measurable.comp (Measurable.prodMk (by fun_prop) hf)
    unfold gain EMGNormalSample.avg
    apply Measurable.div_const
    apply Finset.measurable_sum
    intro i _
    apply Measurable.sub
    · unfold width Supp3BhattVarianceChart.scale
      apply h
      fun_prop
    · apply h
      fun_prop
  have hE : Measurable (fun w : ((Fin n → ℝ) × Param) ↦
      excess w.1 (a w) (gain w.1) (p w).1 (p w).2.1 (p w).2.2) := by
    unfold excess normal scale first second
    fun_prop
  have hz : MeasurableSet {w : ((Fin n → ℝ) × Param) | (p w).2.2 = 0} :=
    measurableSet_eq_fun (by fun_prop) measurable_const
  have hF : Measurable (fun w : ((Fin n → ℝ) × Param) ↦ report w.1 (a w) (gain w.1) 4 (p w)) := by
    unfold report
    dsimp only
    refine Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop)
      (Measurable.prodMk (by fun_prop) (Measurable.prodMk
        (Measurable.ite hz measurable_const measurable_const) ?_)))
    exact measurable_const.mul (Measurable.ite hz measurable_const hE)
  have hx : AEMeasurable (data sample n) P :=
    AEMeasurable.of_eval (fun i ↦ (sample.law i).aemeasurable)
  exact hF.comp_aemeasurable (hx.prodMk (e.measurable_estimate n).aemeasurable)

/-- On the physical branch the indicator and gain are exactly the
zero-half-width decision and the gain over the fitted normal. -/
theorem report_eq (hn : 0 < n) (hq : q ∈ fitDomain)
    (ho : Optimal x (center held x) (empirical x) (gain x) δ (point q)) :
    report x (center held x) (gain x) 4 (point q) =
      (√(n : ℝ) * q.2.1, √(n : ℝ) * ((point q).2.1 - 1), √(n : ℝ) * (q.1 / q.2.2)^4,
        if q.1 = 0 then 1 else 0, 2 * n * (criterion x q - best x (center held x))) := by
  let m := (point q).1
  let s := (point q).2.1
  let t := (point q).2.2
  have hs : 0 < s := div_pos hq.2 (Supp3BhattVarianceChart.scale_pos t)
  have he : (s * width t,m,s * sc t) = q := by
    have hc := (Supp3BhattVarianceChart.scale_pos t).ne'
    change (q.2.2 / sc t * width t,q.2.1,q.2.2 / sc t * sc t) = q
    rw [width, div_mul_cancel₀ _ hc, ← mul_assoc, mul_right_comm, div_mul_cancel₀ _ hc]
    change (q.2.2 * (q.1 / q.2.2),_,_) = _
    rw [mul_div_cancel₀ _ hq.2.ne']
  have hz : t = 0 ↔ q.1 = 0 := by
    change q.1 / q.2.2 = 0 ↔ _
    simp [hq.2.ne']
  have hp : (if t = 0 then 0 else excess x (center held x) (gain x) m s t) =
      criterion x q - best x (center held x) := by
    split
    · rename_i ht
      have ha := ho.2.resolve_right (fun h ↦ h.2.2.2.1.ne' ht)
      rw [ht] at he
      rw [BhattNormalChart.width_zero,show sc 0 = 1 by simp [Supp3BhattVarianceChart.scale],
        mul_zero,mul_one] at he
      rw [← he, BhattNormalChart.normal hn hs]
      unfold m s best
      rw [ha]
      simp
    · have hv := criterion_eq (x := x) (m := m) (t := t) hn hs
      rw [he] at hv
      rw [hv]
      unfold excess best
      ring
  unfold report
  dsimp only
  rw [hp, if_congr hz rfl rfl]
  rfl

end Asymptotics.BhattNormalJoint
