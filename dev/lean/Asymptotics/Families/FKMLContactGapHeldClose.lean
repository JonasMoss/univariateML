module

public import Asymptotics.Families.FKMLContactHeldShape
import all Asymptotics.Families.FKMLContactGapSpanTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projected FKML shape fluctuations with one coordinate held, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

private def slope (L : Bool) (t a b : ℝ) := if L then -t*b/a else t
private def coeff (L : Bool) (t a b : ℝ) := if L then t*b else -t*a

private theorem expansion (L : Bool) {a b t e H : ℝ} (ha : 0 < a) (hb₀ : 0 < b)
    (hb : b = heldShape L t e H a) (N : ℝ) :
    N*(b-t) = slope L t a b * (N*(a-1)) + coeff L t a b*(N*e) - b*(N*H) := by
  have he : b*(1+H-t*(e+heldScale L e a/a-1)) = t*heldScale L e a := by
    have hne : 1+H-t*(e+heldScale L e a/a-1) ≠ 0 := by
      intro h
      simp [heldShape,farShape,h] at hb
      exact hb₀.ne' hb
    rw [hb,heldShape,farShape,div_mul_cancel₀ _ hne]
  cases L <;> simp only [slope,coeff,heldScale,Bool.false_eq_true,↓reduceIte] at he ⊢
  · rw [mul_div_cancel_left₀ _ ha.ne'] at he
    linear_combination N*he
  field_simp at he ⊢
  linear_combination N*he

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem held_close (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (heldMask L) Q) :
    Tendsto (fun i ↦ (√(i.1:ℝ)*(spanShape s t Q i.1 i.2-1),√(i.1:ℝ)*((Q i.1 i.2).2.2-t)) -
      heldProjection L t (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let l := highProbability P
  let N := fun i : ℕ × Ω ↦ √(i.1:ℝ)
  let e := fun i : ℕ × Ω ↦ fixedEdge s t i.1 i.2
  let Y := fun i : ℕ × Ω ↦ bothShift t (Q i.1 i.2)
  let a := fun i : ℕ × Ω ↦ spanShape s t Q i.1 i.2
  let b := fun i : ℕ × Ω ↦ (Q i.1 i.2).2.2
  let z := fun i : ℕ × Ω ↦ heldProjection L t (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2)
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  obtain ⟨B,hB,hfit⟩ := held_fit s L ht hm h
  have ha : Tendsto a l (𝓝 1) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hlim := logWindow_tendsto.const_mul B
    rw [mul_zero] at hlim
    filter_upwards [hfit,highProbability_atTop P (hlim.eventually_lt_const hε)] with i hi h'
    rw [Real.dist_eq,abs_sub_comm,abs_of_nonneg (sub_nonneg.mpr hi.1.2)]
    exact hi.2.1.trans_lt h'
  have hb : Tendsto b l (𝓝 t) := (highProbability_tendsto
    (tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
      (fit_tendsto s ⟨ht'.1,ht'.2.le⟩ h))).snd_nhds.snd_nhds
  have hs : Tendsto (fun i ↦ slope L t (a i) (b i)) l (𝓝 (heldSlope L 1 t)) := by
    cases L
    · simp [slope,heldSlope]; exact tendsto_const_nhds
    simpa only [slope,heldSlope,↓reduceIte,one_pow,div_one,sq,neg_mul,one_mul] using!
      (hb.const_mul (-t)).div ha one_ne_zero
  have hc : Tendsto (fun i ↦ coeff L t (a i) (b i)) l (𝓝 (coeff L t 1 t)) := by
    cases L
    · exact ha.const_mul (-t)
    exact hb.const_mul t
  have he : Tendsto (fun i ↦ N i*e i) l (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [both_root_small s ht hm h rfl rfl (held_free L) (half_pos hε)] with i hi
    rw [Real.dist_eq,sub_zero,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
    exact hi.1.trans_lt (half_lt_self hε)
  have hY : Tendsto (fun i ↦ N i*Y i) l (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [both_root_small s ht hm h rfl rfl (held_free L) (half_pos hε)] with i hi
    rw [Real.dist_eq,sub_zero,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
    exact hi.2.trans_lt (half_lt_self hε)
  have hx := held_shape_close s L ht hm h
  have hv := hs.sub_const (heldSlope L 1 t)
  rw [sub_self] at hv
  have hz := small_mul (raw_score_tight s ht (heldProjection_cont L t).fst) hv
  have h₂ : Tendsto (fun i ↦ N i*(b i-t)-(z i).2) l (𝓝 0) := by
    have hd := (((hs.mul hx).add hz).add (hc.mul he)).sub (hb.mul hY)
    simp only [mul_zero,add_zero,sub_zero] at hd
    apply hd.congr'
    filter_upwards [hfit,slice_max s ht' hm h rfl (held_free L),
      hb.eventually_const_lt ht₀] with i hi hslice hb'
    let q := slice s t i.1 i.2 (Q i.1 i.2)
    have hrec := both_recovers ht₀ (show 0 < q.1.2 from hslice.1.1.1)
    have hh : b i = heldShape L t (e i) (Y i) (a i) := by
      have h₁ : edge q = e i := hslice.2.2.2.1
      have h₂ : q.1.2 = heldScale L (e i) (a i) := hi.2.2.2.2.1
      rw [h₁,h₂] at hrec
      exact (congrArg (fun z : Chart ↦ z.2.2) hrec).symm
    change slope L t (a i) (b i)*(N i*(a i-1)-(z i).1)+
      (slope L t (a i) (b i)-heldSlope L 1 t)*(z i).1+
      coeff L t (a i) (b i)*(N i*e i)-b i*(N i*Y i) =
      N i*(b i-t)-heldSlope L 1 t*(z i).1
    rw [expansion L (show 0 < a i by linarith [show 1/2 ≤ a i from hi.1.1]) hb' hh]
    ring
  exact hx.prodMk_nhds h₂

end Asymptotics.FKMLContact
