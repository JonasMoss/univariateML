module

public import Asymptotics.Families.FKMLMultiLeft
public import Asymptotics.Families.FKMLMultiRepresent
import Asymptotics.Families.FKMLMultiDerivative
import Asymptotics.Families.FKMLMultiTaylor
import Asymptotics.Families.FKMLMultiReference
import all Asymptotics.Families.FKMLPivotLeftPath
import all Asymptotics.Families.FKMLPivotPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform mixed FKML likelihood increments along a fixed endpoint

## Deviations
Issue #114. The positive relative clearance is needed only at the scalar
reference. The slow shape may be at its lower bound. All derivatives use
the analytic extension at interior probability arguments.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

open MultiEdge

variable {q : Chart} {Z : MultiEdge.E → ℝ} {p g b u : ℝ}

private theorem reference_zero (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hb : 0 < 1 + b) (hg : 0 < g) (hu : g = pivotGap k (gap q.2.1 q.2.2 p) b)
    (hu₀ : u ∈ Ioo (0:ℝ) 1) (he : gap q.2.1 q.2.2 u = g)
    (hv : Valid Z (arg k q.2.1 q.2.2 g 0)) :
    logAt q p (pivotStep k q.2.1 b 0) =
      mainLog k q.2.1 q.2.2 g Z 0 - log q.1.2 - (if k then log (1+b) else 0) ∧
    g * pivotRef k q.2.1 q.2.2 u =
      factor k q.2.1 g * smoothPole Z (arg k q.2.1 q.2.2 g 0) - (if k then g else 0) := by
  obtain ⟨hv₀,hgap,hl,hp⟩ := represent k hq ht hb hg hu hv
  have hstep : multiStep k q.2.1 b ((0:V) 0) ((0:V) 1) ((0:V) 2) =
      pivotStep k q.2.1 b 0 := by
    ext i
    cases k <;> fin_cases i <;>
      simp [multiStep, pivotStep, scaleAxisSS, locAxis, ht.ne']
    ring
  rw [hstep] at hl
  have hgap' : gap q.2.1 q.2.2 (prob Z (arg k q.2.1 q.2.2 g 0)) = g := by
    rw [hu] at hgap ⊢
    cases k <;> simpa [multiGap, pivotGap, ht.ne'] using hgap
  have hvu := (gap_strictMonoOn ht q.2.2).injOn hv₀ hu₀ (hgap'.trans he.symm)
  rw [hvu] at hp
  exact ⟨hl, by simpa [multiRef, pivotRef] using hp⟩

private theorem reference_score (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hu : u ∈ Ioo (0:ℝ) 1) (hg : 0 < g) (he : gap q.2.1 q.2.2 u = g)
    (hf : DifferentiableAt ℝ (mainLog k q.2.1 q.2.2 g Z) 0)
    {d : ℝ} (hd : 0 < d) (hv : ∀ x : V, ‖x‖ ≤ d → Valid Z (arg k q.2.1 q.2.2 g x))
    (x : V) (hk : k = true → q.2.1 * x 0 = x 1) :
    fderiv ℝ (mainLog k q.2.1 q.2.2 g Z) 0 x = ⟪score q.2.1 q.2.2 u, x⟫ := by
  apply mainLog_deriv k hq.1 ht hu hf _ x hk
  filter_upwards [Metric.ball_mem_nhds (0:V) hd] with y hy
  have h : g = pivotGap k (gap q.2.1 q.2.2 u) 0 := by simp [pivotGap, he]
  have hy' : ‖y‖ ≤ d := by simpa using (Metric.mem_ball.mp hy).le
  have hl := (represent k hq ht (by norm_num : (0:ℝ) < 1 + 0) hg h (hv y hy')).2.2.1
  simpa using hl

theorem multi_path (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1/2:ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1:ℝ) (1/2)) (c : ℝ) (hc : c ∈ Ioc (0:ℝ) 1) :
    MultiPath k q c := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have hT : LiftTaylor k q.2.1 q.2.2 := fun _ h ↦ uniform_taylor k ht h
  obtain ⟨Z,C,hC,e,he,H⟩ := control k ht hT
  obtain ⟨D,hD,a,ha,hscore⟩ := multi_score_diff k ht hr hc
  obtain ⟨η,hη,_,hsmall⟩ := path_radius ht hr he
  let d := min η (min a (1/4))
  have hd : 0 < d := lt_min hη.1 (lt_min ha (by norm_num))
  have hde : d ≤ e := (min_le_left _ _).trans hη.2
  have hda : d ≤ a := (min_le_right _ _).trans (min_le_left _ _)
  have hd4 : d ≤ 1/4 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨C+D, by positivity,d,hd,?_⟩
  intro p hp u hu b x hb hx hu' hclear hk _
  let G := gap q.2.1 q.2.2 p
  let g := pivotGap k G b
  let M := c * G / 4
  have hG : 0 < G := (rpow_pos_of_pos hp.1 _).trans_le
    (power_le_gap ht₀ hq.2.2 ⟨hp.1.le,(hp.2.trans_le hde).trans he.2⟩)
  have hs := lt_min_iff.mp (hsmall p ⟨hp.1,hp.2.trans_le (min_le_left _ _)⟩)
  have hG' : G < 1/2 := by unfold G; linarith [hs.2,hη.1]
  obtain ⟨hg,hg',hgb⟩ := PivotLeft.gap_bounds k hc ⟨hG,hG'⟩ (hb.trans hd4) hclear
  have hM : 0 < M := div_pos (mul_pos hc.1 hG) (by norm_num)
  have hMg : M ≤ g := (show M ≤ c * G / 2 by unfold M; linarith [mul_pos hc.1 hG]).trans hg'
  have hge : g < e := by
    have hh : 2 * (G + η) < e := hs.1
    have hb' : |b| ≤ η := hb.trans (min_le_left _ _)
    unfold g
    linarith [(abs_le.mp hgb).2]
  have hb₀ : 0 < 1 + b := by linarith [(abs_le.mp hb).1]
  obtain ⟨hf, hvalid⟩ := H g ⟨hg.1,hge⟩
  obtain ⟨hv,hpole,hexp⟩ := hvalid x (hx.trans hde)
  have hdr := reference_score k hq ht₀ hu hg.1 hu' hf he.1 (fun y hy ↦ (hvalid y hy).1) x hk
  rw [hdr] at hexp
  obtain ⟨hlog₀,hp₀⟩ := reference_zero k hq ht₀ hb₀ hg.1 rfl hu hu'
    (hvalid 0 (by simpa using he.1.le)).1
  obtain ⟨hv₀,hvg,hl,hpv⟩ := represent k hq ht₀ hb₀ hg.1 (p := p) rfl hv
  let v := prob Z (arg k q.2.1 q.2.2 g x)
  refine ⟨v, hv₀, hvg, ?_, ?_⟩
  · apply (mul_le_mul_of_nonneg_left hMg (abs_nonneg _)).trans
    have hfac : |factor k q.2.1 g| ≤ 1 := by
      rw [abs_le]
      unfold factor
      split <;> constructor <;> linarith [hg.1, hg.2, ht.2]
    rw [mul_comm, ← abs_of_pos (show 0 < g from hg.1), ← abs_mul, mul_sub]
    rw [hpv,hp₀,sub_sub_sub_cancel_right, ← mul_sub,abs_mul]
    apply (mul_le_mul hfac hpole (abs_nonneg _) zero_le_one).trans
    rw [one_mul]
    exact mul_le_mul_of_nonneg_right (by linarith) (norm_nonneg _)
  have hsc := hscore p ⟨hp.1,hp.2.trans_le hda⟩ u hu b (hb.trans hda) hu' hclear x
  have hrel := (mul_le_mul_of_nonneg_left hMg (abs_nonneg _)).trans hexp
  have hz : pivotFactor k q.2.1 b b = 0 := by simp [pivotFactor]
  rw [multiNet, hz, zero_mul, sub_zero, hl, hlog₀, sub_sub_sub_cancel_right,
    sub_sub_sub_cancel_right]
  have heq : ∀ l y z : ℝ, l - z = (l - y) + (y - z) := by intros; ring
  rw [heq _ ⟪score q.2.1 q.2.2 u,x⟫ ⟪score q.2.1 q.2.2 p,x⟫]
  refine (mul_le_mul_of_nonneg_right (abs_add_le _ _) hM.le).trans ?_
  rw [add_mul]
  apply (add_le_add hrel hsc).trans
  linarith only [mul_nonneg hD.le (sq_nonneg ‖x‖), mul_nonneg
    (show 0 ≤ (2*C+D) * |b| by positivity) (norm_nonneg x)]

end Asymptotics.FKMLMixed
