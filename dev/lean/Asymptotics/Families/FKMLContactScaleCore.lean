module

public import Asymptotics.Families.FKMLContactShapeScale
public import Asymptotics.Families.FKMLRegularTail
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability of the scale score away from the endpoints

Issue #142. Continuity of the inverse on compact probability intervals
suffices. The comparison permits fitted shapes on the contact face.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {r d : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

theorem scale_continuous {u : ℝ} (hu : u ∈ Ioo (0:ℝ) 1) :
    ContinuousAt (scaleScore 1 r) u := by
  have h := sub_pos.mpr hu.2
  have ha := hu.1
  apply ContinuousAt.sub _ continuousAt_const
  apply (quantile_deriv hu).continuousAt.mul
  unfold locationScore contribution
  simp only [sub_self, Real.rpow_zero, zero_mul, zero_div, sub_zero]
  fun_prop (disch := first | left; positivity | positivity)

include hr in
theorem fitted_score_core_at {ε : ℝ} (he : 0 < ε) (hd : 0 < d) (F : ℝ → ℝ → ℝ)
    (hc : ∀ p ∈ Ioo (0:ℝ) 1, ContinuousAt (fun z : ℝ × ℝ ↦ F z.1 z.2) (r,p)) :
    ∀ᶠ q in 𝓝 (trueParam 1 r), ∀ p ∈ core d, ∀ v ∈ Ioo (0:ℝ) 1, q ∈ domain →
      physical q v = physical (trueParam 1 r) p →
      |F q.2.2 v - F r p| < ε := by
  let x := trueParam 1 r
  have hx := (truth_mem (show r ∈ Icc (-1:ℝ) 1 from ⟨hr.1,hr.2.le⟩) scaleOnly).1
  apply (isCompact_Icc (a:=d) (b:=1-d)).eventually_forall_of_forall_eventually
    (P:=fun q p ↦ ∀ v ∈ Ioo (0:ℝ) 1, q ∈ domain → physical q v = physical x p →
      |F q.2.2 v - F r p| < ε)
  intro p hp
  have hu : p ∈ Ioo (0:ℝ) 1 := ⟨hd.trans_le hp.1,hp.2.trans_lt (sub_lt_self _ hd)⟩
  have hF := hc p hu
  obtain ⟨δ,hδ,hclose⟩ := Metric.continuousAt_iff.mp hF (ε/2) (half_pos he)
  let a := min (δ/2) (min (p/2) ((1-p)/2))
  have ha : 0 < a := by
    have := hu.1
    have := sub_pos.mpr hu.2
    unfold a
    positivity
  have ha' : a ≤ δ/2 ∧ a ≤ p/2 ∧ a ≤ (1-p)/2 := by
    simp only [← le_min_iff]; exact le_rfl
  have hl : p-a ∈ Ioo (0:ℝ) 1 := by constructor <;> linarith [hu.2]
  have hh : p+a ∈ Ioo (0:ℝ) 1 := by constructor <;> linarith [hu.1]
  have hL : ContinuousAt (fun z : Chart × ℝ ↦ physical z.1 (p-a)) (x,p) :=
    (physical_continuousAt hl).comp (f:=fun z : Chart × ℝ ↦ (z.1,p-a)) (by fun_prop)
  have hH : ContinuousAt (fun z : Chart × ℝ ↦ physical z.1 (p+a)) (x,p) :=
    (physical_continuousAt hh).comp (f:=fun z : Chart × ℝ ↦ (z.1,p+a)) (by fun_prop)
  have hP : ContinuousAt (fun z : Chart × ℝ ↦ physical x z.2) (x,p) :=
    (physical_deriv x hu).continuousAt.comp (x:=(x,p)) (f:=fun z : Chart × ℝ ↦ z.2) continuousAt_snd
  have hC : ContinuousAt (fun z : Chart × ℝ ↦ F r z.2) (x,p) :=
    hF.comp (x:=(x,p)) (f:=fun z : Chart × ℝ ↦ (r,z.2)) (by fun_prop)
  have hB : ContinuousAt (fun z : Chart × ℝ ↦ z.1.2.2) (x,p) := by fun_prop
  filter_upwards [hL.tendsto.eventually_lt hP.tendsto
    (physical_strictMono hx hl hu (sub_lt_self _ ha)),hP.tendsto.eventually_lt hH.tendsto
    (physical_strictMono hx hu hh (lt_add_of_pos_right _ ha)),
    Metric.tendsto_nhds.mp hB.tendsto δ hδ,
    Metric.tendsto_nhds.mp hC.tendsto (ε/2) (half_pos he)] with z h1 h2 hB' h3 v hv hz he
  have h₁ := (physical_strictMono hz).lt_iff_lt hl hv |>.mp (he.symm ▸ h1)
  have h₂ := (physical_strictMono hz).lt_iff_lt hv hh |>.mp (he.symm ▸ h2)
  have h4 := hclose (x:=(z.1.2.2,v)) (by
    rw [Prod.dist_eq,max_lt_iff]
    exact ⟨hB',by rw [Real.dist_eq,abs_lt]; constructor <;> linarith⟩)
  rw [Real.dist_eq,abs_lt] at h4
  change dist (F r z.2) (F r p) < ε/2 at h3
  rw [Real.dist_eq,abs_lt] at h3
  rw [abs_lt]
  constructor <;> linarith only [h3,h4]

include hr in
theorem fitted_score_core (hd : 0 < d) (F : ℝ → ℝ → ℝ)
    (hc : ∀ p ∈ Ioo (0:ℝ) 1, ContinuousAt (fun z : ℝ × ℝ ↦ F z.1 z.2) (r,p)) :
    ∀ᶠ q in 𝓝 (trueParam 1 r), ∀ p ∈ core d, ∀ v ∈ Ioo (0:ℝ) 1, q ∈ domain →
      physical q v = physical (trueParam 1 r) p →
      |F q.2.2 v - F r p| < 1/8 :=
  fitted_score_core_at hr (by norm_num : (0 : ℝ) < 1/8) hd F hc

include hr in
theorem scale_core (hd : 0 < d) :
    ∀ᶠ q in 𝓝 (trueParam 1 r), ∀ p ∈ core d, ∀ v ∈ Ioo (0:ℝ) 1, q ∈ domain →
      physical q v = physical (trueParam 1 r) p →
      |scaleScore 1 r v - scaleScore 1 r p| < 1/8 :=
  fitted_score_core hr hd (fun _ ↦ scaleScore 1 r)
    (fun p hu ↦ (scale_continuous (r:=r) hu).comp (x:=(r,p)) (f:=Prod.snd) continuousAt_snd)

end Asymptotics.FKMLContact
