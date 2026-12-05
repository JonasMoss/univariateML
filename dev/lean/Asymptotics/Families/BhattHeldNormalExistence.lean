module
public import Asymptotics.Families.BhattHeldNormalWidth
public import Asymptotics.Basic.Argmax
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattHeldNormalExistence
open Asymptotics.Bhatt

/-- Joint continuity of the nonnegative-width fitted log density;
clipping makes a globally continuous extension in the width argument. -/
theorem clipped_log_continuous (m : ℝ) {s : ℝ} (hs : 0<s) :
    Continuous (fun z : ℝ×ℝ ↦ fitLog z.1 (max 0 z.2,m,s)) := by
  let F (q : ℝ×ℝ) (u : ℝ) := φ ((q.1-m+max 0 q.2*u)/s)
  have hI : Continuous (fun q : ℝ×ℝ ↦ ∫ u in Ioc (-1:ℝ) 1,F q u) := by
    apply continuous_iff_continuousAt.mpr
    intro p
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ φ 0)
    · exact Eventually.of_forall fun q ↦ (phi_cont.comp (by fun_prop)).aestronglyMeasurable
    · exact Eventually.of_forall fun q ↦ ae_of_all _ fun u ↦ by
        rw [Real.norm_of_nonneg (phi_pos _).le]
        exact gaussian_peak _
    · exact integrable_const _
    · exact ae_of_all _ fun u ↦ (phi_cont.continuousAt.comp
        (show ContinuousAt (fun q : ℝ×ℝ ↦ (q.1-m+max 0 q.2*u)/s) p by fun_prop)).tendsto
  have he (q : ℝ×ℝ) :
      fitDensity q.1 (max 0 q.2,m,s) = (∫ u in Ioc (-1:ℝ) 1,F q u)/(2*s) := by
    rw [fitDensity_average ⟨le_max_left _ _,hs⟩,intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
  have hD : Continuous (fun q : ℝ×ℝ ↦ fitDensity q.1 (max 0 q.2,m,s)) :=
    (hI.div_const _).congr (fun q ↦ (he q).symm)
  exact hD.log (fun q ↦ (fitDensity_pos ⟨le_max_left _ _,hs⟩ q.1).ne')

/-- A finite data-dependent compact interval suffices for the complete
held-scale/held-location width optimization. The bound is from the
strict uniform density cap, not from a fixed arbitrary truncation. -/
theorem measurable_width_maximizer (m : ℝ) {s : ℝ} (hs : 0<s) (n : ℕ) :
    ∃ f : (Fin n→ℝ)→ℝ, Measurable f ∧ ∀ x, 0≤f x ∧
      IsMaxOn (finLogLikelihood (fun y a ↦ fitLog y (a,m,s)) x) (Ici 0) (f x) := by
  by_cases hn : n=0
  · subst n
    refine ⟨fun _ ↦ 0,measurable_const,fun x ↦ ⟨le_rfl,?_⟩⟩
    intro a ha
    simp [finLogLikelihood]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  let L (x : Fin n→ℝ) (a : ℝ) := finLogLikelihood (fun y a ↦ fitLog y (a,m,s)) x a
  let R (x : Fin n→ℝ) := 1+exp (-(L x 0)/(n:ℝ))
  have hR (x : Fin n→ℝ) : 0<R x := by dsimp [R]; positivity
  have hcont : Continuous (fun q : (Fin n→ℝ)×ℝ ↦ L q.1 (max 0 q.2)) := by
    unfold L finLogLikelihood
    apply continuous_finsetSum
    intro i hi
    exact (clipped_log_continuous m hs).comp
      (show Continuous (fun q : (Fin n→ℝ)×ℝ ↦ (q.1 i,q.2)) by fun_prop)
  have hRcont : Continuous R := by
    have h := hcont.comp (continuous_id.prodMk (continuous_const (y:=(0:ℝ))))
    have h0 : Continuous (fun x ↦ L x 0) := by
      apply h.congr
      intro x
      simp [Function.comp_def]
    exact continuous_const.add (continuous_exp.comp (h0.neg.div_const _))
  let F (x : Fin n→ℝ) (t : ℝ) := L x (R x*max 0 t)
  have hF : Continuous (fun q : (Fin n→ℝ)×ℝ ↦ F q.1 q.2) := by
    have h := hcont.comp (show Continuous (fun q : (Fin n→ℝ)×ℝ ↦
      (q.1,R q.1*max 0 q.2)) by fun_prop)
    apply h.congr
    intro q
    dsimp [F]
    rw [max_eq_right (mul_nonneg (hR q.1).le (le_max_left _ _))]
  obtain ⟨g,hg,hmax⟩ := exists_measurable_argmax_on_compact (I:=Icc (0:ℝ) 1)
    isCompact_Icc ⟨0,by constructor <;> norm_num⟩ hF
  let f (x : Fin n→ℝ) := R x*g x
  refine ⟨f,hRcont.measurable.mul hg,?_⟩
  intro x
  obtain ⟨hgI,hgMax⟩ := hmax x
  have hf : 0≤f x := mul_nonneg (hR x).le hgI.1
  refine ⟨hf,?_⟩
  intro a ha
  change L x a≤L x (f x)
  have hga : F x (g x)=L x (f x) := by unfold F f;rw [max_eq_right hgI.1]
  by_cases h : a≤R x
  · have ht : a/R x∈Icc (0:ℝ) 1 := ⟨div_nonneg ha (hR x).le,(div_le_one (hR x)).mpr h⟩
    have H := hgMax ht
    change F x (a/R x)≤F x (g x) at H
    rw [hga] at H
    convert H using 1
    unfold F
    rw [max_eq_right ht.1]
    congr 1
    field_simp [(hR x).ne']
  · have ha0 : 0<a := (hR x).trans (lt_of_not_ge h)
    have hRlt : exp (-(L x 0)/(n:ℝ))<2*a := by
      dsimp [R] at h
      linarith
    have hlog := log_lt_log (exp_pos _) hRlt
    rw [log_exp] at hlog
    have hbound : L x a≤ -(n:ℝ)*log (2*a) := by
      unfold L finLogLikelihood
      calc
        _ ≤ ∑ _ : Fin n,-log (2*a) := by
          apply Finset.sum_le_sum
          intro i hi
          unfold fitLog
          have hh := log_le_log (fitDensity_pos ⟨ha0.le,hs⟩ (x i))
            (fitDensity_width_bound (p:=(a,m,s)) ⟨ha0.le,hs⟩ ha0 (x i))
          rwa [one_div,log_inv] at hh
        _ = _ := by simp <;> ring
    have hcomp : L x a<L x 0 := by
      have hmul := mul_lt_mul_of_pos_right hlog hn0
      have he : -(L x 0)/(n:ℝ)*(n:ℝ)= -(L x 0) := by field_simp
      rw [he] at hmul
      linarith
    have Hz := hgMax (show (0:ℝ)∈Icc 0 1 by constructor <;> norm_num)
    change F x 0≤F x (g x) at Hz
    rw [hga] at Hz
    have h0 : F x 0=L x 0 := by simp [F]
    rw [h0] at Hz
    exact hcomp.le.trans Hz

/-- Measurable exact finite maximizers exist for every sample size.
This is separate from the asymptotic assertion for all competitive
estimator sequences. -/
theorem measurable_width_estimator {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {m s : ℝ} (hs : 0<s)
    (sample : IIDSample P (law (0,m,s))) :
    ∃ a : EstimatorSequence Ω ℝ, ∀ n,∀ᵐ w ∂P,
      a.estimate n w∈Ici 0 ∧
      IsMaxOn (sampleLogLikelihood sample (fun y t ↦ fitLog y (t,m,s)) n w)
        (Ici 0) (a.estimate n w) := by
  classical
  choose f hf hmax using fun n ↦ measurable_width_maximizer m hs n
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hmeas (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n w ↦ f n (fun i : Fin n ↦ obs i w),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hmeas i)⟩,?_⟩
  intro n
  have he : ∀ᵐ w ∂P,∀ i,sample.obs i w=obs i w :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with w hw
  have hlik : sampleLogLikelihood sample (fun y t ↦ fitLog y (t,m,s)) n w =
      finLogLikelihood (fun y t ↦ fitLog y (t,m,s)) (fun i : Fin n ↦ obs i w) := by
    funext t
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun x ↦ finLogLikelihood (fun y t ↦ fitLog y (t,m,s)) x t)
      (funext fun i : Fin n ↦ hw i)
  rw [hlik]
  exact hmax n _

#print axioms clipped_log_continuous
#print axioms measurable_width_maximizer
#print axioms measurable_width_estimator

end Asymptotics.BhattHeldNormalExistence
end
