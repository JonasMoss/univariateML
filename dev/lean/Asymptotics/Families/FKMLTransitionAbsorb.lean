module

public import Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Families.FKMLTransitionFit
import all Asymptotics.Families.FKMLTransitionCandidate
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Localization of held global fits, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

open RealInnerProductSpace

private theorem complete_square {e a A R d g b : ℝ} {n : ℕ} {v z : V}
    (hz : ‖z‖ ≤ R) (hb : 0 ≤ b) (hv : (√(n:ℝ))⁻¹ * ‖v‖ ≤ e*a/126)
    (hg : |g - (⟪z,v⟫ - ⟪information t v,v⟫/2)| ≤
      (A * √(n:ℝ) * d + 126*(√(n:ℝ))⁻¹ * b + (curvature ht).curvature/4*‖v‖)*‖v‖) :
    let K := 4*(R^2+A^2)/(curvature ht).curvature
    g + (curvature ht).curvature/8*‖v‖^2 ≤ K + K*n*d^2 + e*a*b := by
  let k := (curvature ht).curvature
  have hk : 0 < k := (curvature ht).positive
  have hi := (real_inner_le_norm z v).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  have hc : g ≤ R*‖v‖ + A*√(n:ℝ)*d*‖v‖ - k/4*‖v‖^2 + e*a*b := by
    unfold k
    linarith only [hi,(abs_le.mp hg).2,(curvature ht).lower v,mul_le_mul_of_nonneg_right hv hb]
  suffices R*‖v‖ + A*√(n:ℝ)*d*‖v‖ - k/8*‖v‖^2 ≤
      4*(R^2+A^2)/k + 4*(R^2+A^2)/k*n*d^2 by
    dsimp only
    unfold k at *
    linarith only [hc,this]
  have hs := sq_nonneg (k*‖v‖-8*(A*√(n:ℝ)*d))
  rw [sub_sq,mul_pow (8:ℝ),mul_pow (A*√(n:ℝ)),mul_pow A,sq_sqrt (by positivity)] at hs
  field_simp
  nlinarith only [hs,sq_nonneg (k*‖v‖-8*R),sq_nonneg A,
    mul_nonneg (mul_nonneg (sq_nonneg R) (Nat.cast_nonneg (α:=ℝ) n)) (sq_nonneg d)]

private theorem absorb_cost {e b R C X F D K V : ℝ}
    (he : 0 < e) (he' : e ≤ 1/8) (heb : e*(2+4*R+4*b) ≤ b)
    (hX : 0 ≤ X) (hC : 0 ≤ C) (hlin : F+b*X ≤ C) (hD : F+D ≤ R*X)
    (hlast : V ≤ F+K+e*X+3*e*D) : e*(X+D)+V ≤ C+K := by
  linarith only [hlast,mul_le_mul_of_nonneg_left hlin (show 0 ≤ 1-4*e by linarith),
    mul_le_mul_of_nonneg_left hD (show 0≤4*e by positivity),
    mul_le_mul_of_nonneg_right heb hX,mul_nonneg he.le hC]

private theorem bounds {e k X D W T : ℝ}
    (he : 0 < e) (hk : 0 < k) (hX : 0 ≤ X) (hD : 0 ≤ D)
    (h : e*(X+D)+k/8*W^2 ≤ T) :
    let B := T/e + T/(k/8) + 1
    X ≤ B ∧ D ≤ B ∧ W ≤ B := by
  have ha : X+D ≤ T/e := by
    rw [le_div_iff₀ he]
    linarith only [h,show 0 ≤ k/8*W^2 by positivity]
  have hb : W^2 ≤ T/(k/8) := by
    rw [le_div_iff₀ (by positivity)]
    linarith only [h,show 0 ≤ e*(X+D) by positivity]
  dsimp only
  constructor
  · linarith [sq_nonneg W]
  constructor
  · linarith [sq_nonneg W]
  linarith [sq_nonneg (W-1),sq_nonneg W]

theorem localization_of_subset {g : Free} (hsu : holds t g ⊆ holds t f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t g Q)
    {R : ℝ} (hR : 0 < R) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      let q := Q i.1 i.2
      let p := coords ht hf i.1 q
      |p.1.1|+|p.1.2| ≤ B ∧ endCost s t i.1 i.2 p.1.1 p.1.2 ≤ B ∧
      ‖shapeShift c t i.1 (toChart c t q)‖ ≤ B := by
  obtain ⟨b,hb,hlin⟩ := linear_loss s ht hR
  let e := min (1/8) (b/(2+4*R+4*b))
  have he : 0 < e := by unfold e; positivity
  have he' : e ≤ 1/8 := min_le_left _ _
  have heb : e*(2+4*R+4*b) ≤ b := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  let k := (curvature ht).curvature
  have hk : 0 < k := (curvature ht).positive
  let a := 1/t-1
  have ha : 0 < a := sub_pos.mpr (exponent ht).1
  have hr : t ∈ Range := ⟨ht.1.le,ht.2⟩
  obtain ⟨L,hL,hfix⟩ := sample_gain s ht he (by linarith)
  obtain ⟨A,hA,d,hd,hpath⟩ := path_gain s hr (show 0 < k/4 by positivity)
  let K := 4*(R^2+A^2)/k
  have hK : 0 < K := by unfold K; positivity
  obtain ⟨δ,hδ,hquad⟩ := quadratic s hr (show 0 < (L+K)/(e*a) by positivity)
  refine ⟨(4*R+2+K)/e+(4*R+2+K)/(k/8)+1,by positivity,?_⟩
  filter_upwards [hlin,hfix,hpath,hquad,competitive_of_subset s ht hf hsu hm h
    (lt_min hd (lt_min hδ (lt_min (show 0 < e/16 by positivity)
      (show 0 < e*a/126 by positivity)))),highProbability_atTop P (eventually_gt_atTop 1)]
    with i hl hu hg hq hc hn hdata
  let q := Q i.1 i.2
  let p := coords ht hf i.1 q
  let z := toChart c t q
  have hZ : ‖(scores s t i.1 i.2).2‖ ≤ R :=
    (norm_snd_le (both s ht i.1 i.2).2).trans ((norm_snd_le _).trans hdata.1)
  obtain ⟨hx,hdist,hs,hv⟩ := hc
  have hp := hx.feasibleFit
  have hchart := chart_coords ht hf hn q
  have hsize : distanceSum z = size t i.1 p.1.1 p.1.2 := by
    unfold distanceSum z
    rw [hchart]
    rfl
  obtain ⟨h1,h2⟩ := trial_gaps_pos s hn hp hchart
  have hpen := penalty_bound s ht hn hp hchart
  have hcost := (mul_nonneg ha.le hx.cost).trans hpen
  have hs' := (le_min_iff.mp (le_min_iff.mp hs).2)
  have hfix' := (abs_le.mp (hu _ _ hp.1.1 hp.1.2 (hsize.ge.trans (le_min_iff.mp hs'.2).1))).2
  have hpath' := hg z (lt_min_iff.mp hdist).1 hx.localFit hx.support h1 h2
  have hshape := complete_square ht hZ hx.cost (le_min_iff.mp
    (le_min_iff.mp (le_min_iff.mp hv).2).2).2 hpath'
  have hquad' := hq z hs'.1 h1 h2
  rw [div_mul_eq_mul_div,div_mul_eq_mul_div,div_le_iff₀ (by positivity)] at hquad'
  have hpos := hx.nonneg
  rw [split_gain s ht hf hn] at hpos
  have hD : fixedValue s t i.1 i.2 p.1.1 p.1.2 + endCost s t i.1 i.2 p.1.1 p.1.2 ≤
      R*(|p.1.1|+|p.1.2|) := by
    have aux {x y : ℝ} (hy : |y| ≤ R) : x*y ≤ |x| * R :=
      (le_abs_self _).trans ((abs_mul x y).le.trans (mul_le_mul_of_nonneg_left hy (abs_nonneg _)))
    unfold endCost
    linarith only [aux (x:=p.1.1) hdata.2.1,aux (x:=p.1.2) hdata.2.2.1]
  apply bounds he hk (by positivity) hcost
  apply absorb_cost he he' heb (by positivity) (by positivity : 0 ≤ 4*R+2)
    (hl hdata _ _ hp.1.1 hp.1.2) hD
  have hpen' := mul_le_mul_of_nonneg_left hpen he.le
  dsimp only [p,z,q,K,k,a,endCost] at *
  rw [hsize] at hshape hquad'
  linarith only [hpos,hshape,hquad',hpen',hfix']

theorem localization (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    {R : ℝ} (hR : 0 < R) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      let q := Q i.1 i.2
      let p := coords ht hf i.1 q
      |p.1.1|+|p.1.2| ≤ B ∧ endCost s t i.1 i.2 p.1.1 p.1.2 ≤ B ∧
      ‖shapeShift c t i.1 (toChart c t q)‖ ≤ B :=
  localization_of_subset s ht hf (Subset.refl _) hm h hR

end Asymptotics.FKMLTransition
