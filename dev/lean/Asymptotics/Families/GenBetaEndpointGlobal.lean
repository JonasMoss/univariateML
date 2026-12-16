module

public import Asymptotics.Edge.ConcaveGlobal
public import Asymptotics.Families.GenBetaMovingLimit
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-!
# The global regular endpoint fit with three held beta shapes

With all shapes held, the log likelihood is strictly concave in the
negative log scale throughout the feasible interval. Thus the interior
compact fit furnished by the regular local theorem is already the
unrestricted fit, including after returning to the reported scale.

## Deviations

The regular limit assumes the second shape exceeds two. The criterion
uses minus infinity at contact and outside support. A global fit means
a measurable sequence maximizing with probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaEndpointGlobal

open GenBetaPowerLocal GenBetaMoving
local notation "V" => GenBetaPowerLocal.V
local notation "F" => EuclideanSpace ℝ (Fin 1)

def scale_only : Fin 1 ↪ Fin 4 := ⟨fun _ ↦ 0, fun _ _ _ ↦ Subsingleton.elim _ _⟩

theorem free_zero (t : ℝ) (p : V) (z : F) : freeChart t p scale_only z 0 = z 0 :=
  Held.chart_free scale_only (report t p) z 0

theorem free_tail (t : ℝ) (p : V) (z : F) : tail (freeChart t p scale_only z) = p := by
  apply Eq.trans _ (report_tail t p)
  ext i
  exact Held.chart_held scale_only _ z (i := i.succ)
    (fun ⟨_,h⟩ ↦ i.succ_ne_zero h.symm)

theorem kernel_strict {p : V} (hp : p ∈ positiveDomain) (ha : 1 < p 2) :
    StrictConcaveOn ℝ (Ioi 0) (logKernel p) := by
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex_Ioi _)
    (fun _ hx ↦ (kernel_deriv hp hx).continuousAt.continuousWithinAt)
  rw [isOpen_Ioi.interior_eq]
  intro x hx y hy h
  rw [(kernel_deriv hp hx).deriv, (kernel_deriv hp hy).deriv]
  apply add_lt_add_right
  exact div_lt_div_of_pos_left (mul_pos (sub_pos.mpr ha) hp.1)
    (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hp.1 hx)))
    (sub_lt_sub_right (exp_lt_exp.mpr (mul_lt_mul_of_pos_left h hp.1)) 1)

theorem strict {p : V} (hp : p ∈ positiveDomain) (ha : 1 < p 2) (x : ℝ) :
    StrictConcaveOn ℝ {q : F | 0 < x - q 0} (fun q ↦ logKernel p (x - q 0)) := by
  have hk := kernel_strict hp ha
  have he (u v : F) (a b : ℝ) (hab : a + b = 1) :
      x - (a • u + b • v) 0 = a • (x - u 0) + b • (x - v 0) := by
    change x - (a * u 0 + b * v 0) = a * (x - u 0) + b * (x - v 0)
    linear_combination -x * hab
  constructor
  · intro u hu v hv a b ha' hb hab
    change 0 < x - (a • u + b • v) 0
    rw [he u v a b hab]
    exact hk.1 hu hv ha' hb hab
  intro u hu v hv hne a b ha' hb hab
  have hd : x - u 0 ≠ x - v 0 := by
    intro h
    apply hne
    ext i
    rw [Fin.eq_zero i]
    exact sub_right_injective h
  dsimp only
  rw [he u v a b hab]
  exact hk.2 hu hv hd ha' hb hab

theorem fit_eq (t y : ℝ) (p : V) (q : F) :
    fitLog t y (freeChart t p scale_only q) =
      if 0 < t + exp y - q 0 then (logKernel p (t + exp y - q 0) : EReal) else ⊥ := by
  rw [fitLog, free_tail, free_zero]
  rfl

theorem log_density (t y : ℝ) (p : V) (q : F) :
    fitLog t y (freeChart t p scale_only q) =
      ENNReal.log (ENNReal.ofReal (density 0 p (t + exp y - q 0))) := by
  have he : density (q 0) p (t + exp y) = density 0 p (t + exp y - q 0) := by
    simp only [density, sub_zero, sub_pos]
  rw [fitLog_eq, free_tail, free_zero, he, LocalRootExtended.densityLog, ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem zero_slack : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simp [not_le.mpr hε]

/-- Global existence and restriction without imposing a compact domain. -/
theorem global_compact {p : V} (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (s : IIDSample P (law p)) {K : Set F} (hK : IsCompact K)
    (hKD : K ⊆ Metric.closedBall (Held.freeTruth scale_only (report t p))
      (regularRadius hp hreg t))
    (ht : Held.freeTruth scale_only (report t p) ∈ interior K) :
    (∃ m, Frechet.ExtendedMaximizes s
      (fun y q ↦ fitLog t y (freeChart t p scale_only q)) univ m) ∧
    ∀ m, Frechet.ExtendedMaximizes s
      (fun y q ↦ fitLog t y (freeChart t p scale_only q)) univ m →
      Frechet.ExtendedMaximizes s (fun y q ↦ fitLog t y (freeChart t p scale_only q)) K m := by
  let L := fun y q ↦ fitLog t y (freeChart t p scale_only q)
  refine ConcaveGlobal.global (L := L) s (fun y ↦ strict hp (by linarith) (t + exp y))
    (fun y q h ↦ (fit_eq t y p q).trans (ite_eq_left h))
    (fun y q h ↦ (fit_eq t y p q).trans (ite_eq_right h))
    (interior_subset ht) ?_ hK ?_ ?_
  · intro y
    change 0 < t + exp y - t
    linarith [exp_pos y]
  · apply usc_extended_total (g := fun z : ℝ × F ↦ density 0 p (t + exp z.1 - z.2 0))
      _ (fun y q ↦ log_density t y p q)
    exact ((continuous_density hp hreg 0).comp
      (show Continuous (fun z : ℝ × F ↦ t + exp z.1 - z.2 0) by fun_prop)).continuousOn
  · intro m hm
    have hm' : Frechet.ExtendedMaximizes s L K m := hm
    exact (compact_slice_limit hp hreg t scale_only s hK hKD ht m (fun _ _ ↦ 0)
      (fun _ _ ↦ le_rfl) zero_slack hm'.near_zero).2.2

theorem global_limit {p : V} (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : Frechet.ExtendedMaximizes s
      (fun y q ↦ fitLog t y (freeChart t p scale_only q)) univ m) :
    Efficient P (fun n ↦ reportedMap scale_only ∘ m.estimate n)
      (reportedMap scale_only (Held.freeTruth scale_only (report t p)))
      (Reparam.targetInformation
        (reportedJacobian scale_only (Held.freeTruth scale_only (report t p)))
        ((jointInformation p).submatrix scale_only scale_only)) := by
  obtain ⟨K,hK,hKD,ht⟩ := exists_compact_slice hp hreg t scale_only
  have hc := (global_compact hp hreg t s hK hKD ht).2 m hm
  exact reported_compact_slice_limit hp hreg t scale_only s hK hKD ht m (fun _ _ ↦ 0)
    (fun _ _ ↦ le_rfl) zero_slack hc.near_zero

theorem dossier_max_iff (t : ℝ) (p : V) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω F) :
    Frechet.ExtendedMaximizes s
      (fun y q ↦ dossierLog t y (freeChart t p scale_only q)) univ m ↔
    Frechet.ExtendedMaximizes s
      (fun y q ↦ fitLog t y (freeChart t p scale_only q)) univ m := by
  simpa only [Frechet.ExtendedNearMaximizes, Frechet.ExtendedMaximizes, IsMaxOn,
    IsMaxFilter, Filter.EventuallyLE, eventually_principal, EReal.coe_zero, add_zero] using
      dossier_near_iff t p scale_only s univ m (fun _ _ ↦ 0)

theorem reported_global_limit {p : V} (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : Frechet.ExtendedMaximizes s
      (fun y q ↦ dossierLog t y (freeChart t p scale_only q)) univ m) :
    Efficient P (fun n ↦ reportedMap scale_only ∘ m.estimate n)
      (reportedMap scale_only (Held.freeTruth scale_only (report t p)))
      (Reparam.targetInformation
        (reportedJacobian scale_only (Held.freeTruth scale_only (report t p)))
        ((jointInformation p).submatrix scale_only scale_only)) :=
  global_limit hp hreg t s m ((dossier_max_iff t p s m).mp hm)

/-- Physical data are X = b exp(-exp Y) with log-gap Y and b = exp(-t). -/
noncomputable def scaleLaw (t : ℝ) (p : V) :=
  (law p).map (fun y ↦ exp (-(t + exp y)))

/-- Per-observation dossier log likelihood. The trial coordinate ranges
over the whole real line, so exp(-q₀) ranges over all positive scales. -/
noncomputable def scaleLog (p : V) (x : ℝ) (q : F) :=
  if 0 < x ∧ x < exp (-(q 0)) then
    (UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ x) (exp (-(q 0))) (p 1) (p 2) (p 0) : EReal)
  else ⊥

theorem scaleLog_eq (t y : ℝ) (p : V) (q : F) :
    scaleLog p (exp (-(t + exp y))) q = dossierLog t y (freeChart t p scale_only q) := by
  have hh (i : Fin 3) : freeChart t p scale_only q i.succ = p i :=
    congrArg (fun v : V ↦ v i) (free_tail t p q)
  simp only [scaleLog, dossierLog, free_zero, and_iff_right (exp_pos _)]
  rw [show freeChart t p scale_only q 1 = p 0 from hh 0,
    show freeChart t p scale_only q 2 = p 1 from hh 1,
    show freeChart t p scale_only q 3 = p 2 from hh 2]

omit [IsProbabilityMeasure P] in
theorem lift_scale (t : ℝ) (p : V) (s : IIDSample P (scaleLaw t p)) :
    ∃ v : IIDSample P (law p), ∀ᵐ ω ∂P, ∀ n,
      extendedTotal s (scaleLog p) n ω =
        extendedTotal v (fun y q ↦ dossierLog t y (freeChart t p scale_only q)) n ω := by
  have hf : Measurable (fun y : ℝ ↦ exp (-(t + exp y))) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (-log x - t)) := by fun_prop
  obtain ⟨v,hv⟩ := IIDSample.lift_map (ν := law p) hf hg (by intro y; simp) rfl s
  refine ⟨v, ?_⟩
  filter_upwards [hv] with ω hw
  intro n
  funext q
  apply Finset.sum_congr rfl
  intro i _
  rw [← hw i]
  exact scaleLog_eq t (v.obs i ω) p q

/-- Measurable fits of the physical likelihood exist with probability
tending to one. Every such selection gives the same efficient limit. -/
theorem physical_global {p : V} (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (s : IIDSample P (scaleLaw t p)) :
    (∃ m, Frechet.ExtendedMaximizes s (scaleLog p) univ m) ∧
    ∀ m, Frechet.ExtendedMaximizes s (scaleLog p) univ m →
      Efficient P (fun n ↦ reportedMap scale_only ∘ m.estimate n)
        (reportedMap scale_only (Held.freeTruth scale_only (report t p)))
        (Reparam.targetInformation
          (reportedJacobian scale_only (Held.freeTruth scale_only (report t p)))
          ((jointInformation p).submatrix scale_only scale_only)) := by
  obtain ⟨v,hv⟩ := lift_scale t p s
  constructor
  · obtain ⟨K,hK,hKD,ht⟩ := exists_compact_slice hp hreg t scale_only
    obtain ⟨m,hm⟩ := (global_compact hp hreg t v hK hKD ht).1
    have hd : ExactMaximum P
        (extendedTotal v (fun y q ↦ dossierLog t y (freeChart t p scale_only q))) univ m :=
      (dossier_max_iff t p v m).mpr hm
    exact ⟨m, hd.congr_ae (g := extendedTotal s (scaleLog p))
      (hv.mono fun _ h n ↦ (h n).symm)⟩
  intro m hm
  have hd : ExactMaximum P (extendedTotal s (scaleLog p)) univ m := hm
  exact reported_global_limit hp hreg t v m (hd.congr_ae hv)

end Asymptotics.GenBetaEndpointGlobal
end
