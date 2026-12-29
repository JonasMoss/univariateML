module

public import Asymptotics.Families.FKMLTransitionPenalty
import all Asymptotics.Families.FKMLJointAssembly
import Mathlib.Tactic

set_option linter.style.header false

/-! # Shape movement on bounded transition trials, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)

def fitted (n : ℕ) (p : Coordinates) := toChart c t (trial ht hf n p)

theorem near_window {R d A ε : ℝ} (hR : 0 < R) (hd : 0 < d) (hA : 0 < A) (he : 0 < ε) :
    ∀ᶠ n in atTop, ∀ (w : Ω) (p : Coordinates), p ∈ feasible s (shapes t f) t n w →
      ‖p‖ ≤ R → endCost s t n w p.1.1 p.1.2 ≤ R →
      let z := fitted ht hf n p
      z ∈ localSet c t ∧ dist z (truth c t) < d ∧ costError s t A n w z ≤ ε := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hα := sub_pos.mpr (exponent ht).1
  have hzero := (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop
  have ha := hzero.const_mul (R+1)
  have hb := hzero.const_mul (126*(R/(1/t-1)))
  rw [mul_zero] at ha hb
  filter_upwards [trial_window ht hf R one_pos,small_size ht hR
    (lt_min (half_pos hd) (show 0 < ε/2/A by positivity)),ha.eventually (gt_mem_nhds hd),
    hb.eventually (ge_mem_nhds (half_pos he)),eventually_gt_atTop 1] with n hw hs hi hj hn w p hp hu hg
  let z := fitted ht hf n p
  obtain ⟨hz,_,hx,hv⟩ := hw p hp.2 hu
  have h₁ : z.1 = (fixedChart t n p).1 := hx
  have h₂ : ‖shapeShift c t n z - p.2‖ < 1 := hv
  obtain ⟨hl,hr⟩ := trial_gaps_pos s hn hp h₁
  have ha' : 0 < √(n:ℝ) := by positivity
  have hsize := hs p.1.1 p.1.2 ((norm_fst_le p.1).trans ((norm_fst_le p).trans hu))
    ((norm_snd_le p.1).trans ((norm_fst_le p).trans hu))
  have heq : distanceSum z = size t n p.1.1 p.1.2 := by rw [distanceSum,h₁]; rfl
  have hb' : ‖shapeShift c t n z‖ ≤ R+1 := by
    linarith only [h₂,norm_sub_norm_le (shapeShift c t n z) p.2,(norm_snd_le p).trans hu]
  refine ⟨?_,?_,?_⟩
  · have hσ := hz.1
    have aux {a b : ℝ} (ha : 0 < a) (hb : a < b) : a/b ∈ Ioo (0:ℝ) 1 :=
      ⟨div_pos ha (ha.trans hb),(div_lt_one (ha.trans hb)).mpr hb⟩
    have h0 := supported_trial s ht hn hp h₁ 0 (by omega)
    exact ⟨aux hσ hz.bounds.1,aux (by positivity) hz.bounds.2,h0.1.trans h0.2⟩
  · change dist z (truth c t) < d
    rw [Prod.dist_eq,max_lt_iff]
    change dist z.1 0 < d ∧ dist z.2 (c,t) < d
    rw [dist_zero_right,dist_eq_norm]
    constructor
    · have hle : ‖z.1‖ ≤ distanceSum z := by
        rw [Prod.norm_def,norm_eq_abs,norm_eq_abs,distanceSum]
        exact max_le (le_add_of_nonneg_right (abs_nonneg _)) (le_add_of_nonneg_left (abs_nonneg _))
      rw [heq] at hle
      exact (hle.trans (hsize.1.trans (min_le_left _ _))).trans_lt (half_lt_self hd)
    have hu' : ‖z.2 - (c,t)‖ ≤ ‖vec (z.2 - (c,t))‖ := Assembly.embed_le _
    rw [shapeShift,norm_smul,norm_eq_abs,abs_of_pos ha',mul_comm,← le_div_iff₀ ha',
      div_eq_mul_inv] at hb'
    exact (hu'.trans hb').trans_lt hi
  have hpen := (le_div_iff₀ hα).mpr
    ((mul_comm _ _).le.trans ((penalty_bound s ht hn hp h₁).trans hg))
  have hsmall := (le_div_iff₀ hA).mp (hsize.2.trans (min_le_right _ _))
  have hb'' := mul_le_mul_of_nonneg_left hpen (show 0 ≤ 126*(√(n:ℝ))⁻¹ by positivity)
  change 126*(R/(1/t-1))*(√(n:ℝ))⁻¹ ≤ ε/2 at hj
  change costError s t A n w z ≤ ε
  rw [costError,heq]
  linarith only [hsmall,hb'',hj]

end Asymptotics.FKMLTransition
