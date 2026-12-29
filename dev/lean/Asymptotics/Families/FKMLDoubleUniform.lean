module

public import Asymptotics.Families.FKMLDoubleMovement
import all Asymptotics.Families.FKMLJointAssembly
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform shape scores in the double-critical experiment

## Deviations
Issue #142. The score estimate holds on every bounded set of simultaneous
trials. Transferring it to a global maximizer requires localization.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free)

private theorem bounded_path {R d : ℝ} (hd : 0 < d) :
    ∀ᶠ n in atTop, ∀ p ∈ admissible f, ‖p‖ ≤ R →
      ‖shift f n p‖ ≤ R+1 ∧ ‖(fitted f n p).1‖ ≤ R / criticalRate n ∧
      dist (fitted f n p) (truth c c) < d := by
  have ha := (criticalRate_atTop.inv_tendsto_atTop.const_mul R)
  have hb := ((tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.const_mul (R+1))
  rw [mul_zero] at ha hb
  filter_upwards [trial_window f R one_pos,ha.eventually (gt_mem_nhds hd),
    hb.eventually (gt_mem_nhds hd),eventually_gt_atTop 1] with n ht h₁ h₂ hn
  intro p hp hu
  obtain ⟨_,_,he,hx⟩ := ht p hp hu
  let q := fitted f n p
  have hr := rate_pos hn
  have hs : 0 < √(n:ℝ) := by positivity
  have hv : ‖shift f n p‖ ≤ R+1 := by
    change ‖shift f n p-p.2‖ < 1 at hx
    linarith only [hx,norm_sub_norm_le (shift f n p) p.2,(norm_snd_le p).trans hu]
  have hw : ‖q.1‖ ≤ R / criticalRate n := by
    change ‖(FKMLGlobal.toChart c c (trial f n p)).1‖ ≤ _
    rw [he,trialChart,Prod.norm_def,max_le_iff]
    constructor <;> rw [norm_eq_abs,abs_div,abs_of_pos hr] <;>
      exact div_le_div_of_nonneg_right ((PiLp.norm_apply_le p.1 _).trans
        ((norm_fst_le p).trans hu)) hr.le
  refine ⟨hv,hw,?_⟩
  change dist q (truth c c) < d
  rw [Prod.dist_eq,max_lt_iff]
  change dist q.1 0 < d ∧ dist q.2 (c,c) < d
  rw [dist_zero_right,dist_eq_norm]
  constructor
  · exact hw.trans_lt (by rw [div_eq_mul_inv]; exact h₁)
  have hz : ‖q.2 - (c,c)‖ ≤ ‖vec (q.2 - (c,c))‖ := Assembly.embed_le _
  change ‖√(n:ℝ) • vec (q.2 - (c,c))‖ ≤ R+1 at hv
  rw [norm_smul,norm_eq_abs,abs_of_pos hs,mul_comm,← le_div_iff₀ hs,div_eq_mul_inv] at hv
  exact (hz.trans hv).trans_lt h₂

theorem relative_scores {R ε η : ℝ} (hR : 0 < R) (hε : 0 < ε) (hη : 0 < η) :
    ∃ d > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : V × V,
      ‖(fitted f i.1 p).1‖ ≤ R / criticalRate i.1 →
      dist (fitted f i.1 p) (truth c c) < d →
      ScoreBound s f i.1 i.2 p (ε + η * ‖shift f i.1 p‖) := by
  have hH := hessian_control_wide s half_range half_range
    (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info_wide half_range half_range)
  obtain ⟨d,hd,hh⟩ := hH η hη
  obtain ⟨S,hS,hm⟩ := movement s hR hε
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp hS
  have hf : (ShapeRange ×ˢ ShapeRange : Set Pair) ∈ 𝓝 (c,c) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨half_range,half_range⟩
  obtain ⟨b,hb,hshape⟩ := Metric.mem_nhds_iff.mp hf
  refine ⟨_,lt_min ha (lt_min hb hd),?_⟩
  filter_upwards [hh,hm,sample_inside s,highProbability_atTop P (eventually_gt_atTop 0)]
    with i hJ hmove hp hn p he hq x hx
  let q := fitted f i.1 p
  let v := q.2 - (c,c)
  have hpath (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :=
    (Mixed.path_dist c c q hy).trans_lt hq
  have hz := hmove _ (hsub (Metric.mem_ball.mpr (lt_min_iff.mp (hpath x hx)).1)) he
  have hc (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (Assembly.line c c v y).1 ∈ ShapeRange ∧ (Assembly.line c c v y).2 ∈ ShapeRange ∧
      ∀ u : Pair, ‖u‖ ≤ 1 → ‖Assembly.variation s c c (Assembly.line c c v y).1
        (Assembly.line c c v y).2 i.1 i.2 u‖ ≤ η := by
    have hu := (lt_min_iff.mp (hpath y hy)).2
    rw [Prod.dist_eq] at hu
    have ht : dist (Assembly.line c c v y) (c,c) < min b d := (le_max_right _ _).trans_lt hu
    have hk := hshape (Metric.mem_ball.mpr (lt_min_iff.mp ht).1)
    exact ⟨hk.1,hk.2,hJ _ _ (lt_min_iff.mp ht).2⟩
  have hu := Assembly.path_bound_wide s half_mem.1 half_mem.1 (Nat.cast_pos.mpr hn) hη hp hc hx
  have hi := add_le_add hz hu
  rw [← dist_eq_norm,← dist_eq_norm] at hi
  rw [← dist_eq_norm]
  exact (dist_triangle _ _ _).trans hi

theorem uniform_scores : UniformScores s f := by
  intro R hR ε hε
  let η := (ε/2)/(R+1)
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨d,hd,hh⟩ := relative_scores s f hR (half_pos hε) hη
  filter_upwards [hh,highProbability_atTop P (bounded_path f (R:=R) hd)]
    with i h hw p hmem hnorm x hx
  obtain ⟨hs,he,hq⟩ := hw p hmem hnorm
  have ht : η * ‖shift f i.1 p‖ ≤ ε/2 := (mul_le_mul_of_nonneg_left hs hη.le).trans_eq
    (div_mul_cancel₀ _ (by positivity))
  exact (h p he hq x hx).trans ((add_le_add le_rfl ht).trans_eq (add_halves ε))

end Asymptotics.FKMLDouble
