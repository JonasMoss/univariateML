module

public import Asymptotics.Families.EMGNormalJoint

set_option linter.style.header false

/-! # Affine transport for the three EMG branches

Positive affine transformations preserve all feasible comparisons,
including translated exponentials with observations at the endpoint.
The width fraction is unchanged by this transformation.

## Deviations

The true normal location and SD enter the standardized report. The
global optimization is over the original physical model.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalJoint
open Face NormalFaceFit EMGNormalChart EMGRegular
open LeftEMGEdgeFull (Model feasible likelihood)
open UnivariateML.SkewLSGaussian (Φ φ phi_pos)

variable {n : ℕ} {x : Fin n → ℝ} {p : Point} {m s : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

noncomputable def move (m s : ℝ) (p : Point) : Point :=
  (m+s*p.1,s*p.2.1,p.2.2)

noncomputable def translate (m s : ℝ) : Model → Model
  | .smooth p => .smooth (LeftEMGNormalMgf.par (m+s*p 0) (s*p 1) (p 2/s))
  | .gaussian a u => .gaussian (m+s*a) (s*u)
  | .hard e c => .hard (m+s*e) (c/s)

theorem translated_decode (m : ℝ) (_hs : 0 < s) (p : Point) :
    decode (move m s p) = translate m s (decode p) := by
  unfold move decode
  by_cases h : p.2.2 = 0
  · rw [ite_eq_left h,ite_eq_left h]; rfl
  rw [ite_eq_right h,ite_eq_right h]
  apply congrArg Model.smooth
  change LeftEMGNormalMgf.par (m+s*p.1-s*p.2.1*p.2.2)
    (s*p.2.1*√(1-p.2.2^2)) (s*p.2.1*p.2.2)⁻¹ =
    LeftEMGNormalMgf.par (m+s*(p.1-p.2.1*p.2.2))
      (s*(p.2.1*√(1-p.2.2^2))) ((p.2.1*p.2.2)⁻¹ / s)
  congr 1
  · ring
  · ring
  · rw [mul_assoc s, mul_inv_rev, div_eq_mul_inv]

theorem undo (m : ℝ) (hs : 0 < s) (z : Model) :
    translate m s (translate (-m/s) s⁻¹ z) = z := by
  cases z with
  | gaussian a u =>
    simp only [translate]
    congr 1 <;> field_simp
    ring
  | hard e c =>
    simp only [translate]
    congr 1 <;> field_simp
    ring
  | smooth q =>
    apply congrArg Model.smooth
    ext i
    fin_cases i
    · change m+s*(-m/s+s⁻¹*q 0) = q 0
      field_simp
      ring
    · change s*(s⁻¹*q 1) = q 1
      field_simp
    · change q 2/s⁻¹/s = q 2
      field_simp

theorem translate_feasible (m : ℝ) (hs : 0 < s) (hn : 0 < n) (z : Model)
    (hz : z ∈ feasible hn x) :
    translate m s z ∈ feasible hn (fun i ↦ m+s*x i) := by
  cases z with
  | smooth q =>
    have hq : q ∈ domain := hz
    exact LeftEMGNormalMgf.par_mem (mul_pos hs hq.1) (div_pos hq.2 hs)
  | gaussian a u => exact mul_pos hs (show 0 < u from hz)
  | hard e c =>
    refine ⟨?_,div_pos hz.2 hs⟩
    apply Finset.le_inf'
    intro i _
    exact add_le_add_right (mul_le_mul_of_nonneg_left
      (hz.1.trans (Twopiece4GedProfilePath.first_le hn x i)) hs.le) m

private theorem log_smooth (m : ℝ) (hs : 0 < s) {q : Parameter} (hq : q ∈ domain) (y : ℝ) :
    logDensity (m+s*y) (LeftEMGNormalMgf.par (m+s*q 0) (s*q 1) (q 2/s)) =
      logDensity y q - log s := by
  have hp := LeftEMGNormalMgf.par_mem (m := m+s*q 0) (mul_pos hs hq.1) (div_pos hq.2 hs)
  rw [logDensity_formula hp, logDensity_formula hq]
  change log (q 2/s) + (q 2/s * (s*q 1))^2/2 - q 2/s * (m+s*y-(m+s*q 0)) +
    log (Φ ((m+s*y-(m+s*q 0))/(s*q 1) - q 2/s * (s*q 1))) = _
  rw [log_div hq.2.ne' hs.ne', show q 2/s * (s*q 1) = q 2*q 1 by field_simp,
    show m+s*y-(m+s*q 0) = s*(y-q 0) by ring, mul_div_mul_left _ _ hs.ne',
    show q 2/s * (s*(y-q 0)) = q 2*(y-q 0) by field_simp]
  ring

private theorem log_gaussian (m : ℝ) (hs : 0 < s) (a : ℝ) {u : ℝ} (hu : 0 < u) (y : ℝ) :
    log (normalDensity (m+s*a) (s*u) (m+s*y)) = log (normalDensity a u y) - log s := by
  rw [normal_logDensity_formula _ (mul_pos hs hu), normal_logDensity_formula _ hu,
    log_div (phi_pos _).ne' (mul_pos hs hu).ne', log_mul hs.ne' hu.ne',
    log_div (phi_pos _).ne' hu.ne']
  field_simp
  ring

theorem translate_likelihood (m : ℝ) (hs : 0 < s) (hn : 0 < n) (z : Model)
    (hz : z ∈ feasible hn x) :
    likelihood (fun i ↦ m+s*x i) (translate m s z) = likelihood x z - (n:ℝ)*log s := by
  have finish (f : Fin n → ℝ) :
      (∑ i, (f i - log s)) = (∑ i, f i) - (n:ℝ)*log s := by
    simp [Finset.sum_sub_distrib]
  cases z with
  | smooth q =>
    have hq : q ∈ domain := hz
    simp only [translate,likelihood,log_smooth m hs hq,finish]
  | gaussian a u =>
    have hu : 0 < u := hz
    simp only [translate,likelihood,log_gaussian m hs a hu,finish]
  | hard e c =>
    have hc : 0 < c := hz.2
    have he (y : ℝ) : log (c/s) - c/s * (m+s*y-(m+s*e)) = log c - c*(y-e) - log s := by
      rw [log_div hc.ne' hs.ne']
      field_simp
      ring
    simp only [translate, likelihood, he,finish]

theorem move_global (m : ℝ) (hs : 0 < s) (h : Global x p) :
    Global (fun i ↦ m+s*x i) (move m s p) := by
  obtain ⟨hp,hn,hmax⟩ := h
  refine ⟨⟨mul_pos hs hp.1,hp.2⟩, hn,?_⟩
  apply isMaxOn_iff.mpr
  intro z hz
  have hz' := translate_feasible (-m/s) (inv_pos.mpr hs) hn z hz
  have he : (fun i ↦ -m/s + s⁻¹*(m+s*x i)) = x := by
    funext i
    field_simp
    ring
  rw [he] at hz'
  have ht := translate_likelihood m hs hn _ hz'
  rw [undo m hs] at ht
  rw [ht, translated_decode m hs, translate_likelihood m hs hn _ (feasible_decode hn x hp)]
  exact sub_le_sub (hmax hz') le_rfl

noncomputable def normalize (m s : ℝ) (p : Point) : Point :=
  ((p.1-m)/s,p.2.1/s,p.2.2)

theorem normalize_global (m : ℝ) (hs : 0 < s) (h : Global x p) :
    Global (fun i ↦ (x i-m)/s) (normalize m s p) := by
  rw [show (fun i ↦ (x i-m)/s) = fun i ↦ -m/s + s⁻¹*x i by funext; ring,
    show normalize m s p = move (-m/s) s⁻¹ p by
      exact Prod.ext (by dsimp [normalize,move]; ring)
        (Prod.ext (by dsimp [normalize,move]; ring) rfl)]
  exact move_global _ (inv_pos.mpr hs) h

theorem standard_law (m : ℝ) (hs : 0 < s) :
    (gaussianReal m (s ^ 2).toNNReal).map (fun x ↦ (x-m)/s) = N := by
  have h : NNReal.mk (s^2) (sq_nonneg s) = (s ^ 2).toNNReal := by
    apply NNReal.eq
    rw [Real.coe_toNNReal _ (sq_nonneg s)]
    rfl
  have he : (fun x : ℝ ↦ (x-m)/s) = (fun x : ℝ ↦ x/s) ∘ (fun x : ℝ ↦ x-m) := rfl
  rw [he, ← Measure.map_map (by fun_prop) (by fun_prop),
    gaussianReal_map_sub_const, gaussianReal_map_div_const, sub_self, zero_div,
    h, div_self (Real.toNNReal_pos.mpr (sq_pos_of_pos hs)).ne']

noncomputable def sampleStd (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal)) :
    IIDSample P N where
  obs i w := (a.obs i w-m)/s
  independent := a.independent.comp (fun _ x ↦ (x-m)/s) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x : ℝ ↦ (x-m)/s) N (gaussianReal m (s ^ 2).toNNReal) from
    ⟨by fun_prop,standard_law m hs⟩).comp (a.law i)

noncomputable def estimatorStd (m s : ℝ) (e : EstimatorSequence Ω Point) :
    EstimatorSequence Ω Point :=
  ⟨fun n w ↦ normalize m s (e.estimate n w),
    fun n ↦ (show Measurable (normalize m s) by unfold normalize; fun_prop).comp
      (e.measurable_estimate n)⟩

def Successful (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal))
    (e : EstimatorSequence Ω Point) : Prop :=
  ∀ᶠ w in highProbability P, Global (fun i : Fin w.1 ↦ a.obs i w.2) (e.estimate w.1 w.2)

theorem standardized (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal))
    (e : EstimatorSequence Ω Point) (he : Successful a e) :
    ∀ᶠ w in highProbability P, Global (data (sampleStd hs a) w.1 w.2)
      ((estimatorStd m s e).estimate w.1 w.2) :=
  he.mono fun _ h ↦ normalize_global m hs h

end Asymptotics.EMGNormalJoint
