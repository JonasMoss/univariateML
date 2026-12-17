module
public import Asymptotics.Families.Disc2BurrClosureFit
public import UnivariateML.Family.ShapeFacesParetoIV

set_option linter.style.header false

/-! # Pareto IV at a fixed threshold with unknown scale

Subtract the threshold and measure scales relative to the true scale.
The ordinary likelihood on the original observations agrees with the
Burr log-data likelihood up to a common Jacobian. Positive width wins
in the completed problem exactly when the ordinary supremum is attained,
including a tie with a sharp fit.

## Deviations

The sample must lie strictly above the threshold. The completion here
adjoins the supported Pareto trace. It need not attain a maximum on
every sample. The separate probability argument supplies attainment
with probability tending to one.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.ParetoIVFree
open Disc2BurrGlobalRate

variable {n : ℕ} {μ s : ℝ} {x : Fin n → ℝ}

def ordinary : Set Burr.Chart := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0

noncomputable def logLik (μ : ℝ) (x : Fin n → ℝ) (q : Burr.Chart) :=
  UnivariateML.ShapeFacesParetoIV.logLik x μ q.1 q.2.1 q.2.2

noncomputable def data (μ s : ℝ) (x : Fin n → ℝ) (i : Fin n) := log ((x i - μ) / s)

noncomputable def normalize (s : ℝ) (q : Burr.Chart) : Burr.Chart :=
  (q.1, q.2.1, log (q.2.2 / s))

noncomputable def physical (s : ℝ) (p : Burr.Chart) : Burr.Chart :=
  (p.1 * p.2.2, p.2.2⁻¹, s * exp p.2.1)

theorem bijective (hs : 0 < s) : BijOn (normalize s) ordinary Burr.domain := by
  let g (q : Burr.Chart) : Burr.Chart := (q.1, q.2.1, s * exp q.2.2)
  have h (q : Burr.Chart) (hq : q ∈ ordinary) : g (normalize s q) = q := by
    have ht : 0 < q.2.2 := hq.2.2
    unfold normalize g
    simp only [exp_log (div_pos ht hs)]
    exact Prod.ext rfl (Prod.ext rfl (by dsimp; field_simp))
  refine ⟨fun q hq ↦ ⟨hq.1,hq.2.1,mem_univ _⟩,
    fun q hq r hr he ↦ (h q hq).symm.trans ((congrArg g he).trans (h r hr)), ?_⟩
  intro q hq
  refine ⟨g q, ⟨hq.1,hq.2.1,mul_pos hs (exp_pos _)⟩, ?_⟩
  simp [normalize, g, hs.ne']

theorem density_change (hs : 0 < s) (hx : ∀ i, μ < x i) (q : Burr.Chart) (hq : q ∈ ordinary) :
    logLik μ x q = (∑ i, Burr.logDensity (data μ s x i) (normalize s q)) +
      (-(∑ i, log (x i - μ))) := by
  have ht : 0 < q.2.2 := hq.2.2
  unfold logLik UnivariateML.ShapeFacesParetoIV.logLik
  rw [← sub_eq_add_neg, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hi := sub_pos.mpr (hx i)
  unfold Burr.logDensity Burr.z data normalize UnivariateML.BurrHeld.softplus
  simp only [Real.rpow_def_of_pos (div_pos hi ht), log_div hi.ne' ht.ne', log_div ht.ne' hi.ne',
    log_div hi.ne' hs.ne', log_div ht.ne' hs.ne']
  rw [show q.2.1 * (log (x i - μ) - log s - (log q.2.2 - log s)) =
    (log (x i - μ) - log q.2.2) * q.2.1 by ring]
  ring

def wins (d : Fin n → ℝ) (p : Burr.Chart) : Prop :=
  admissible d p ∧ IsMaxOn (value d) {q | admissible d q} p

theorem supremum (hs : 0 < s) (hx : ∀ i, μ < x i) {p : Burr.Chart}
    (hp : wins (data μ s x) p) :
    IsLUB (logLik μ x '' ordinary) (value (data μ s x) p + (-(∑ i, log (x i - μ)))) :=
  (UnivariateML.Transfer.isLUB_iff (bijective hs) (density_change hs hx) _).mpr
    (Disc2BurrClosureFit.fit_isLUB _ hp.1 hp.2)

theorem realize (hs : 0 < s) (hx : ∀ i, μ < x i) {p : Burr.Chart}
    (hp : wins (data μ s x) p) (hw : 0 < p.2.2) :
    physical s p ∈ ordinary ∧ IsMaxOn (logLik μ x) ordinary (physical s p) := by
  have hq : physical s p ∈ ordinary :=
    ⟨mul_pos hp.1.1 hw, inv_pos.mpr hw, mul_pos hs (exp_pos _)⟩
  have he : normalize s (physical s p) = BurrParetoEdge.chart p.1 p.2.1 p.2.2 := by
    simp [normalize, physical, BurrParetoEdge.chart, hs.ne']
  refine ⟨hq, fun q h ↦ ?_⟩
  change logLik μ x q ≤ logLik μ x (physical s p)
  rw [density_change hs hx _ hq, he, ← value_finite _ hp.1.1 hw]
  exact (supremum hs hx hp).1 (mem_image_of_mem _ h)

private theorem ordinary_win {d : Fin n → ℝ} {q : Burr.Chart} (hq : q ∈ Burr.domain)
    (hm : IsMaxOn (fun v ↦ ∑ i, Burr.logDensity (d i) v) Burr.domain q) :
    ∃ p, wins d p ∧ 0 < p.2.2 := by
  let p : Burr.Chart := (q.1 * q.2.1, q.2.2, q.2.1⁻¹)
  have hd : 0 < p.1 := mul_pos hq.1 hq.2.1
  have hw : 0 < p.2.2 := inv_pos.mpr hq.2.1
  have he : value d p = ∑ i, Burr.logDensity (d i) q := by
    have h : BurrParetoEdge.chart p.1 p.2.1 p.2.2 = q := by
      simp [BurrParetoEdge.chart, p, hq.2.1.ne']
    exact (value_finite d hd hw).trans (congrArg (fun v ↦ ∑ i, Burr.logDensity (d i) v) h)
  refine ⟨p, ⟨⟨hd, hw.le, fun h ↦ (hw.ne' h).elim⟩, ?_⟩, hw⟩
  intro v hv
  change value d v ≤ value d p
  change admissible d v at hv
  rw [he]
  rcases hv.2.1.eq_or_lt with hz | hpos
  · obtain ⟨r,hr,ht⟩ := Disc2BurrClosureFit.sharp_approximable d hv.1 (hv.2.2 hz.symm)
    have heq : (v.1, v.2.1, 0) = v := Prod.ext rfl (Prod.ext rfl hz)
    rw [heq] at ht
    exact le_of_tendsto ht (.of_forall fun j ↦ hm (hr j))
  · rw [show value d v = _ from value_finite d hv.1 hpos]
    exact hm (BurrParetoEdge.chart_mem hv.1 hpos)

def finiteMLE (μ : ℝ) (x : Fin n → ℝ) := ∃ q ∈ ordinary, IsMaxOn (logLik μ x) ordinary q

theorem finite_iff (hs : 0 < s) (hx : ∀ i, μ < x i) :
    finiteMLE μ x ↔ ∃ p, wins (data μ s x) p ∧ 0 < p.2.2 := by
  constructor
  · intro h
    obtain ⟨q,hq,hm⟩ := (UnivariateML.Transfer.exists_max_iff
      (g := fun v ↦ ∑ i, Burr.logDensity (data μ s x i) v) (bijective hs)
      (density_change hs hx)).mp h
    exact ordinary_win hq hm
  · rintro ⟨p,hp,hw⟩
    exact ⟨_, realize hs hx hp hw⟩

end Asymptotics.ParetoIVFree
