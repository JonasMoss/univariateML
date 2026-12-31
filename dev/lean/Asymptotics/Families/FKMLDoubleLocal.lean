module

public import Asymptotics.Families.FKMLDoubleTransfer
import all Asymptotics.Families.FKMLDoubleTrial
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape localization at bounded double-critical endpoints

## Deviations
Issue #142. The comparison trial keeps both fitted endpoints and sets
the residual shape coordinate to zero. The endpoint gain cancels.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free)

private theorem radius {x z : V} {g R : ℝ} (hz : ‖z‖ ≤ R)
    (hg : -2 ≤ g)
    (ht : |g - (⟪z,x⟫ - ⟪J x,x⟫ / 2)| ≤ (1 + shapeInfo.curvature/4 * ‖x‖) * ‖x‖) :
    ‖x‖ ≤ max 1 ((R+3)*4/shapeInfo.curvature) := by
  by_cases h : ‖x‖ ≤ 1
  · exact le_max_of_le_left h
  apply le_max_of_le_right
  apply (le_div_iff₀ shapeInfo.positive).mpr
  apply le_of_mul_le_mul_right _ (zero_lt_one.trans (lt_of_not_ge h))
  have hi := (real_inner_le_norm z x).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  nlinarith only [hi,shapeInfo.lower x,hg,(abs_le.mp ht).2,lt_of_not_ge h]

private theorem split_shape_bound {n : ℕ} {p : V × V} (hn : 0 < n)
    (ha : |(rates n).2| ≤ 1) (hz : Regular (assemble f (rates n) p))
    (hw : ∀ j, width (assemble f (rates n) p) j ≤ 2) :
    ‖p.2‖ ≤ 2 * ‖shift f n p‖ + ‖liftShape f‖ * ‖p.1‖ := by
  let y := (rates n).2 • liftShape f p.1
  have hy : ‖y‖ ≤ ‖liftShape f‖ * ‖p.1‖ := by
    unfold y
    rw [norm_smul,norm_eq_abs]
    exact (mul_le_of_le_one_left (norm_nonneg _) ha).trans ((liftShape f).le_opNorm _)
  have h : ‖p.2 + y‖ ≤ 2 * ‖shift f n p‖ := by
    change ‖p.2 + y‖ ≤ 2 * ‖shapeShift c c n (trial f n p)‖
    rw [shift_eq f hn hz]
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow,EuclideanSpace.norm_sq_eq,EuclideanSpace.norm_sq_eq,Finset.mul_sum]
    apply Finset.sum_le_sum
    intro j _
    have hd := hz.1.trans (hz.2 j)
    rw [← mul_pow]
    apply pow_le_pow_left₀ (norm_nonneg _) _ 2
    change ‖(p.2+y) j‖ ≤ 2 * ‖(p.2+y) j / width (assemble f (rates n) p) j‖
    rw [norm_div,norm_eq_abs (width _ _),abs_of_pos hd,← mul_div_assoc,le_div_iff₀ hd,mul_comm]
    exact mul_le_mul_of_nonneg_right (hw j) (norm_nonneg _)
  exact (norm_le_norm_add_norm_sub (p.2+y) p.2).trans
    (add_le_add h (by simpa using hy))

theorem local_radius {R : ℝ} (hR : 0 < R) :
    ∃ d > (0:ℝ), ∃ B ≥ R, ∀ᶠ i in highProbability P, ‖scores s i.1 i.2‖ ≤ R →
      ∀ p ∈ admissible f, ‖p.1‖ ≤ R →
      Regular (assemble f (rates i.1) p) → (∀ j, width (assemble f (rates i.1) p) j ≤ 2) →
      dist (fitted f i.1 p) (truth c c) < d →
      IsMaxOn (total s i.1 i.2) (heldSet f) (trial f i.1 p) → ‖p‖ ≤ B := by
  obtain ⟨d,hd,hs⟩ := relative_scores s f hR one_pos
    (show 0 < shapeInfo.curvature/4 from by have := shapeInfo.positive; positivity)
  let A := max 1 ((R+3)*4/shapeInfo.curvature)
  refine ⟨d,hd,max R (2*A+‖liftShape f‖*R),le_max_left _ _,?_⟩
  have hr : ∀ᶠ n in atTop, |(rates n).2| ≤ 1 :=
    (((continuous_snd.tendsto _).comp rates_zero).abs.eventually (gt_mem_nhds (by simp : |(0 : ℝ × ℝ).2| < 1))).mono
      fun _ h ↦ le_of_lt h
  filter_upwards [hs,actual_window s f hR one_pos,quadratic_window s f (uniform_scores s f)
    hR one_pos,highProbability_atTop P hr,highProbability_atTop P (eventually_gt_atTop 1)]
    with i hscore hw hquad ha hn hZ p hp he hz hwidth hd' hmax
  have hpos := rate_pos hn
  have hb : ‖(fitted f i.1 p).1‖ ≤ R / criticalRate i.1 := by
    change ‖(toChart c c (trial f i.1 p)).1‖ ≤ _
    rw [trial_ends f hz,trialChart,Prod.norm_def,max_le_iff]
    constructor <;> rw [norm_eq_abs,abs_div,abs_of_pos hpos] <;>
      exact div_le_div_of_nonneg_right ((PiLp.norm_apply_le p.1 _).trans he) hpos.le
  obtain ⟨hf,hu⟩ := hw p.1 hp.1 he
  have hm : p.1 ∈ ends (fixedFlags true true) := full_ends (Or.inl ⟨rfl,rfl⟩) _
  obtain ⟨hl,hv,ht⟩ := moving_eq s f hz ((supported_iff s hn hm).mpr ⟨hm,hf.2⟩)
  obtain ⟨hq,hg,hc⟩ := hquad hZ (p.1,0) ⟨hp.1,(shapes f).zero_mem⟩
    (by simp [Prod.norm_def,he])
  have hi := show total s i.1 i.2 (trial f i.1 (p.1,0)) ≤ _ from hmax hq
  rw [hg,ht,EReal.coe_le_coe_iff,add_le_add_iff_left] at hi
  simp only [cost,criterion,map_zero,inner_zero_right,zero_div,sub_zero,add_zero] at hc
  unfold movingGain at hi hc
  have hg' : -2 ≤ shapeGain s c c i.1 i.2 (fitted f i.1 p) := by
    linarith only [hi,(abs_lt.mp hc).1,(abs_lt.mp hu).2]
  have hh := shape_gain_taylor s half_mem.1 half_mem.1 hl hv (by omega)
    (Z := (scores s i.1 i.2).2.2) (hscore p hb hd')
  have hx : ‖shift f i.1 p‖ ≤ A := radius
    ((norm_snd_le _).trans ((norm_snd_le _).trans hZ)) hg' hh
  rw [Prod.norm_def]
  exact max_le_max he ((split_shape_bound f (by omega) ha hz hwidth).trans
    (add_le_add (by gcongr) (by gcongr)))

end Asymptotics.FKMLDouble
