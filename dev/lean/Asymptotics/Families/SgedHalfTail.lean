module
public import Asymptotics.Families.SgedHalfPath
public import Asymptotics.Chaining.ScalarPathTail
import all Asymptotics.Chaining.L2PathShell
set_option linter.style.header false
set_option maxHeartbeats 500000
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law)
local notation "U" => EuclideanSpace ℝ (Fin 1)

theorem sideScore_shift_memLp {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (left : Bool) (t : ℝ) : MemLp (sideScore (shift p t) left) 2 (law p) := by
  apply ((score_shift_bounds hp hv hv1 t).1.norm).mono' ((sideScore_joint_measurable p left).comp
    (measurable_const.prodMk measurable_id)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖sideScore (shift p t) left x‖≤‖joinScore (shift p t) x‖
  rw [sideScore_eq]
  split <;> split <;> simp

theorem half_normalizedL2 {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (left : Bool) :
    Tendsto (fun h : ℝ ↦ ∫ x,((halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1)/h-
      sideScore p left x)^2 ∂law p) (𝓝[≠] 0) (𝓝 0) := by
  let := probability hp
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have hl := sideScore_L2 hp hv hv1 left
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp (hl.eventually (Iio_mem_nhds (half_pos hε)))
  have hnear : ∀ᶠ h : ℝ in 𝓝[≠] 0, |h|<δ :=
    nhdsWithin_le_nhds (by
      rw [show {x : ℝ | |x|<δ}=Metric.ball 0 δ from by ext x;simp [Metric.mem_ball]]
      exact Metric.ball_mem_nhds 0 hδ)
  filter_upwards [hnear,(show ∀ᶠ h : ℝ in 𝓝[≠] 0,h≠0 from self_mem_nhdsWithin)] with h hh h0
  let g (u x : ℝ) := sideScore (shift p (p.2.1+u*h)) left x-sideScore p left x
  have hm : Measurable (sideScore p left) := by
    unfold sideScore
    exact (halfPower_measurable p left _).const_mul _
  have hpair : Measurable (fun z : ℝ × ℝ ↦ (p.2.1+z.1*h,z.2)) := by fun_prop
  have hg : Measurable (Function.uncurry g) :=
    ((sideScore_joint_measurable p left).comp hpair).sub (hm.comp measurable_snd)
  have hLp (u : ℝ) : MemLp (g u) 2 (law p) :=
    (sideScore_shift_memLp hp hv hv1 left _).sub (sideScore_memLp hp hv left)
  have hbound (u : ℝ) (hu : u∈Icc (0:ℝ) 1) : (∫ x,g u x^2 ∂law p)≤ε/2 := by
    apply le_of_lt
    apply hsmall
    rw [Metric.mem_ball,Real.dist_eq,add_sub_cancel_left,abs_mul,abs_of_nonneg hu.1]
    exact (mul_le_of_le_one_left (abs_nonneg h) hu.2).trans_lt hh
  have hAE : ∀ᵐ u ∂Chaining.unitPath, u∈Icc (0:ℝ) 1 := by
    unfold Chaining.unitPath
    exact ae_restrict_mem measurableSet_Icc
  have hI := Chaining.path_integral_sq_le (μ := Chaining.unitPath) g hg (C := ε/2)
    (by positivity) (ae_of_all _ hLp) (hAE.mono hbound)
  have he (x : ℝ) : (∫ u,g u x ∂Chaining.unitPath) =
      (halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1)/h-sideScore p left x :=
    half_path hp left x p.2.1 h h0
  have h' : (∫ x,((halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1)/h-
      sideScore p left x)^2 ∂law p)≤ε/2 := by
    have hh := hI.2
    simp_rw [he] at hh
    exact hh
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (integral_nonneg fun x ↦ sq_nonneg _)]
  exact h'.trans_lt (by linarith)

theorem half_contrast_memLp {p : Parameter} (hp : p∈domain) (hv1 : p.1≤1) (left : Bool) (t : ℝ) :
    MemLp (fun x ↦ halfCriterion p left x t-halfCriterion p left x p.2.1) 2 (law p) := by
  let := probability hp
  have hm (s : ℝ) : Measurable (fun x ↦ halfCriterion p left x s) :=
    (halfPower_measurable (shift p s) left _).neg
  apply MemLp.of_bound ((hm t).sub (hm p.2.1)).aestronglyMeasurable (shiftBound p t)
  filter_upwards [] with x
  change |halfCriterion p left x t-halfCriterion p left x p.2.1|≤shiftBound p t
  unfold halfCriterion
  rw [halfLoss_max (shift_mem hp t),halfLoss_max (shift_mem hp p.2.1)]
  cases left
  · simp only [Bool.false_eq_true,ite_false,shift]
    rw [show -((max (x-t) 0/p.2.2.2)^p.1)- -((max (x-p.2.1) 0/p.2.2.2)^p.1) =
      -((max (x-t) 0/p.2.2.2)^p.1-(max (x-p.2.1) 0/p.2.2.2)^p.1) by ring,abs_neg]
    have h := positivePart_power_difference hp.1 hv1 hp.2.2 (a := x-t) (b := x-p.2.1)
    rw [show x-t-(x-p.2.1)=p.2.1-t by ring,abs_sub_comm p.2.1 t] at h
    exact h.trans (le_add_of_nonneg_left (rpow_nonneg (div_nonneg (abs_nonneg _) hp.2.1.le) _))
  · simp only [ite_true,shift]
    rw [show -((max (t-x) 0/p.2.2.1)^p.1)- -((max (p.2.1-x) 0/p.2.2.1)^p.1) =
      -((max (t-x) 0/p.2.2.1)^p.1-(max (p.2.1-x) 0/p.2.2.1)^p.1) by ring,abs_neg]
    have h := positivePart_power_difference hp.1 hv1 hp.2.1 (a := t-x) (b := p.2.1-x)
    rw [show t-x-(p.2.1-x)=t-p.2.1 by ring] at h
    exact h.trans (le_add_of_nonneg_right (rpow_nonneg (div_nonneg (abs_nonneg _) hp.2.2.le) _))

theorem half_contrast_first {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (left : Bool) :
    Tendsto (fun h : ℝ ↦ (∫ x,halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1 ∂law p)/h)
      (𝓝[≠] 0) (𝓝 (∫ x,sideScore p left x ∂law p)) := by
  let := probability hp
  have hl := half_normalizedL2 hp hv hv1 left
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  filter_upwards [hl.eventually (Iio_mem_nhds (show 0<ε^2 by positivity))] with h hh
  let f (x : ℝ) := (halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1)/h-sideScore p left x
  have hf : MemLp f 2 (law p) :=
    ((half_contrast_memLp hp hv1 left (p.2.1+h)).mul_const h⁻¹).sub (sideScore_memLp hp hv left)
  have hm : (∫ x,f x ∂law p)^2≤∫ x,f x^2 ∂law p :=
    (show ConvexOn ℝ univ (fun z : ℝ ↦ z^2) from (show Even (2:ℕ) by decide).convexOn_pow).map_integral_le
      (continuous_pow 2).continuousOn isClosed_univ (by simp) (hf.integrable (by norm_num)) hf.integrable_sq
  have he : (∫ x,f x ∂law p)=
      (∫ x,halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1 ∂law p)/h-
        ∫ x,sideScore p left x ∂law p := by
    unfold f
    rw [integral_sub ((half_contrast_memLp hp hv1 left _).integrable (by norm_num) |>.div_const _)
      ((sideScore_memLp hp hv left).integrable (by norm_num)),integral_div]
  rw [Real.dist_eq,← he]
  have hh' : (∫ x,f x ∂law p)^2<ε^2 := hm.trans_lt hh
  exact (abs_lt.mpr (by constructor <;> nlinarith [sq_nonneg ((∫ x,f x ∂law p)+ε),sq_nonneg ((∫ x,f x ∂law p)-ε)]))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem half_shell_tail {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (left : Bool)
    (sample : IIDSample P (law p)) :
    ∃ ρ>0, ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∃ C : ℝ≥0∞, C<∞ ∧ ∀ r, 0<r → r≤ρ → ∀ n (a : ℝ), 0<a →
        P {w | ¬ ∀ u : Metric.closedBall (0:U) 1,
          |Chaining.empiricalProcess sample (Chaining.shellClass (fun x u ↦ halfCriterion p left x (u 0))
            (fun x ↦ Held.scalar (sideScore p left x)) (Held.scalar p.2.1) r) n u w|<a}
          ≤ C*(L r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
  let := probability hp
  have h := Chaining.scalar_path_tail (halfCriterion p left) (fun x t ↦ sideScore (shift p t) left x) p.2.1
    (fun t ↦ (halfPower_measurable (shift p t) left _).neg)
    (halfCriterion_continuous hp left)
    ((sideScore_joint_measurable p left).comp measurable_swap)
    (sideScore_shift_memLp hp hv hv1 left)
    (by simpa only [shift_self] using sideScore_L2 hp hv hv1 left)
    (by intro x s t ht
        have he := half_path hp left x s (t-s) (sub_ne_zero.mpr ht)
        rw [show s+(t-s)=t by ring] at he
        simpa only [shift_self] using he)
    sample
  simpa only [shift_self] using h
end Asymptotics.SgedSubunit
end
