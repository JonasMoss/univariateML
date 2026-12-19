module

public import Asymptotics.Families.Supp3STSymmetric
public import Asymptotics.Families.SkewTFaceDirect

set_option linter.style.header false

/-! # Efficient coordinates for the skew-t fit at standard normal truth

Use the centred skew-normal coordinates on the face. Subtracting reciprocal
degrees of freedom from the centred scale removes its contribution to
the shape score at truth. This linear change preserves convexity.

## Deviations

The centre is the standard normal. The chart covers finite slants.
Continuity of the inverse cubic transformation suffices here.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (N V domain ell)
open Supp3STSymmetric (directPoint directPoint_continuousAt directPoint_zero)
open Singular.SkewNormal (centeredDomain truth truth_mem toDirect toDirect_mem)
noncomputable section

def ctr (r : V) : N := WithLp.toLp 2 ![r 0, 1 + r 1 - r 3, r 2]

def phys (r : V) := directPoint (ctr r) (r 3)

def obj (x : ℝ) (r : V) := ell x (phys r)

def space : Set V := {r | ctr r ∈ centeredDomain ∧ r 3 ∈ Icc (0 : ℝ) 1}

theorem ctr_zero : ctr 0 = truth := by
  ext i
  fin_cases i <;> simp [ctr, truth]

theorem continuous_ctr : Continuous ctr := by
  unfold ctr
  fun_prop

theorem zero_mem : (0 : V) ∈ space := by
  exact ⟨ctr_zero.symm ▸ truth_mem, by simp⟩

theorem phys_zero : phys 0 = Twopiece3NormalDirect.truth truth := by
  rw [phys, ctr_zero, PiLp.zero_apply, directPoint_zero,
    Singular.SkewNormal.truthAt_standard.symm, Singular.SkewNormal.toDirect_truthAt]

theorem phys_last (r : V) : phys r 3 = r 3 := by
  simp [phys, directPoint, Supp3STDirectLip.axis, Twopiece3NormalDirect.truth]

theorem phys_mem {r : V} (hr : r ∈ space) : phys r ∈ domain := by
  refine ⟨?_, by rw [phys_last]; exact hr.2⟩
  simpa [phys, directPoint, Supp3STDirectLip.axis, Twopiece3NormalDirect.truth] using
    (show 0 < toDirect (ctr r) 1 from toDirect_mem hr.1)

theorem phys_continuousAt {r : V} (hr : ctr r ∈ centeredDomain) : ContinuousAt phys r := by
  let e : V → N × ℝ := fun q ↦ (ctr q, q 3)
  have he : ContinuousAt e r :=
    (continuous_ctr.prodMk (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3)).continuousAt
  have hd : ContinuousAt (fun p : N × ℝ ↦ directPoint p.1 p.2) (e r) :=
    directPoint_continuousAt hr (r 3)
  have h := hd.comp he
  unfold phys
  simpa only [Function.comp_def, e] using h

theorem phys_continuousAt_zero : ContinuousAt phys 0 := phys_continuousAt zero_mem.1

theorem phys_measurable : Measurable phys := by
  have ht : Continuous (Twopiece3NormalDirect.truth : N → V) := by
    unfold Twopiece3NormalDirect.truth
    fun_prop
  have h₁ := ht.measurable.comp (Singular.SkewNormal.toDirect_measurable.comp
    continuous_ctr.measurable)
  exact h₁.add ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).measurable.smul
    (measurable_const (a := Supp3STDirectLip.axis)))

theorem obj_joint_measurable : Measurable (fun p : ℝ × V ↦ obj p.1 p.2) :=
  Twopiece3NormalDirect.ell_joint_measurable.comp
    (measurable_fst.prodMk (phys_measurable.comp measurable_snd))

theorem obj_measurable (r : V) : Measurable (fun x ↦ obj x r) :=
  Twopiece3NormalDirect.ell_measurable _

theorem space_convex : Convex ℝ space := by
  intro q hq r hr a b ha hb hab
  have hc : ctr (a • q + b • r) = a • ctr q + b • ctr r := by
    ext i
    fin_cases i <;> simp [ctr]
    linarith
  have hh : Convex ℝ centeredDomain := by
    intro x hx y hy u v hu hv huv
    have hs := (convex_Ioi (0 : ℝ)) hx.1 hy.1 hu hv huv
    have ht := (convex_Ioo (-Singular.SkewNormal.gstar) Singular.SkewNormal.gstar)
      (abs_lt.mp hx.2) (abs_lt.mp hy.2) hu hv huv
    exact ⟨hs, abs_lt.mpr ht⟩
  exact ⟨hc.symm ▸ hh hq.1 hr.1 ha hb hab, (convex_Icc (0 : ℝ) 1) hq.2 hr.2 ha hb hab⟩

theorem halfball : ∃ ρ > 0, ∀ q ∈ Metric.closedBall (0 : V) ρ, 0 ≤ q 3 → q ∈ space := by
  have hc : ∀ᶠ q in 𝓝 (0 : V), ctr q ∈ centeredDomain :=
    continuous_ctr.continuousAt.tendsto (Singular.SkewNormal.centeredDomain_open.mem_nhds
      zero_mem.1)
  have ht : ∀ᶠ q in 𝓝 (0 : V), q 3 < 1 :=
    (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.tendsto
      (gt_mem_nhds (by simp))
  obtain ⟨ρ, hρ, h⟩ := Metric.mem_nhds_iff.mp (hc.and ht)
  refine ⟨ρ / 2, half_pos hρ, fun q hq hq' ↦ ?_⟩
  have hs := h (Metric.closedBall_subset_ball (half_lt_self hρ) hq)
  exact ⟨hs.1, hq', hs.2.le⟩

end
end Asymptotics.SkewTSym
end
