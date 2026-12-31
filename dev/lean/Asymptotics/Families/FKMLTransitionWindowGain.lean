module

public import Asymptotics.Families.FKMLTransitionGain
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed likelihood at the separated optimizer, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face Asymptotics.Endpoint
open Asymptotics.FKMLJoint Asymptotics.FKMLMixed
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) (C : Submodule ℝ FKMLJoint.V)

def endCost (t : ℝ) (n : ℕ) (w : Ω) (x y : ℝ) :=
  x*reference (leftGaps s c t) n w + y*residualAt (rightGaps s c t) n w 0 -
    fixedValue s t n w x y

include ht in
theorem small_size {R δ : ℝ} (hR : 0 < R) (hd : 0 < δ) :
    ∀ᶠ n in atTop, ∀ x y : ℝ, |x| ≤ R → |y| ≤ R →
      size t n x y ≤ δ ∧ √(n:ℝ)*size t n x y ≤ δ := by
  have h := (((rates_zero ht).fst_nhds.snd_nhds.add (rates_zero ht).snd_nhds).mul_const R)
  simp only [Prod.fst_zero,Prod.snd_zero,zero_add,zero_mul] at h
  filter_upwards [h.eventually (ge_mem_nhds hd),eventually_gt_atTop 1] with n hn hn' x y hx hy
  have ha : (1:ℝ) < n := by exact_mod_cast hn'
  have hb : 0 < √(log (n:ℝ)) := sqrt_pos.mpr (log_pos ha)
  have hc : 1 ≤ √(n:ℝ) := Real.one_le_sqrt.mpr ha.le
  have hg : 0 < √(n:ℝ) := by positivity
  suffices √(n:ℝ)*size t n x y ≤ δ from
    ⟨(le_mul_of_one_le_left (by unfold size; positivity) hc).trans this,this⟩
  change ((√(log (n:ℝ)))⁻¹ + √(n:ℝ)/(n:ℝ)^t)*R ≤ δ at hn
  apply le_trans _ hn
  rw [size,abs_div,abs_div,abs_of_pos (FKMLDouble.rate_pos hn'),
    abs_of_pos (by positivity : 0 < (n:ℝ)^t),criticalRate,sqrt_mul (by positivity)]
  apply le_trans (b := √(n:ℝ)*(R/(√(n:ℝ)*√(log (n:ℝ)))+R/(n:ℝ)^t)) (by gcongr)
  exact le_of_eq (by field_simp)

theorem bounded_optimum {Q : ℕ × Ω → Prop}
    (h : ∀ R > (0:ℝ), ∀ᶠ i in highProbability P,
      let p := optimum s ht C i.1 i.2
      p ∈ feasible s C t i.1 i.2 → ‖p‖ ≤ R → ‖(scores s t i.1 i.2).2‖ ≤ R →
      endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R → Q i) :
    ∀ᶠ i in highProbability P, Q i := by
  apply highProbability_of_bounded (boundedInProbability_of_limit (both_limit s ht))
  intro A hA
  apply highProbability_of_bounded (boundedInProbability_of_limit (project_limit s ht C))
  intro B hB
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (reference_limit (leftGaps s c t) (domain_mem ht)))
  intro D hD
  apply highProbability_of_bounded (truth_tight ht FKMLDouble.half_domain (rightGaps s c t))
  intro E hE
  let R := A+B+(B*D+B*E+2*A)
  filter_upwards [project_max s ht C,h R (by unfold R; positivity)]
    with i hp hi he hd hb ha
  let p := optimum s ht C i.1 i.2
  have hu : ‖p‖ ≤ B := (norm_fst_le _).trans hb
  have hv : ‖(scores s t i.1 i.2).2‖ ≤ A :=
    (norm_snd_le (both s ht i.1 i.2).2).trans ((norm_snd_le _).trans ha)
  apply hi hp.1 (hu.trans (by unfold R; linarith [mul_pos hB hD,mul_pos hB hE]))
    (hv.trans (by unfold R; linarith [mul_pos hB hD,mul_pos hB hE]))
  have hx : |p.1.1| ≤ B := (norm_fst_le _).trans ((norm_fst_le _).trans hu)
  have hy : |p.1.2| ≤ B := (norm_snd_le _).trans ((norm_fst_le _).trans hu)
  have hg : |objective t c (rightGaps s c t) i.1 i.2 p.1.2| ≤ A :=
    (norm_snd_le _).trans ((norm_fst_le _).trans ha)
  have hf : |FKMLCritical.gain (leftGaps s c t) i.1 i.2 p.1.1| ≤ A :=
    (norm_snd_le _).trans ((norm_fst_le _).trans ((norm_snd_le _).trans ha))
  have aux {x y L : ℝ} (hx : |x| ≤ B) (hy : ‖y‖ ≤ L) : x*y ≤ B*L :=
    (le_abs_self _).trans (by rw [abs_mul]; exact mul_le_mul hx hy (abs_nonneg _) hB.le)
  change endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R
  unfold endCost fixedValue R
  linarith only [aux hx hd,aux hy he,(abs_le.mp hg).1,(abs_le.mp hf).1,hA,hB]

include ht in
theorem fixed_on_budget {R : ℝ} (hR : 0 < R) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      ∀ p : Coordinates, p ∈ feasible s C t i.1 i.2 → ‖p‖ ≤ R →
      endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R →
      |actualFixed s t i.1 i.2 p.1.1 p.1.2 - fixedValue s t i.1 i.2 p.1.1 p.1.2| < ε := by
  let e := min 1 (ε/2/(3*R))
  have he' : 0 < e := by unfold e; positivity
  have hR' : e*(3*R) ≤ ε/2 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨K,hK,hu⟩ := sample_gain s ht he' (min_le_left _ _)
  let d := min (e/16) (√(ε/4/K))
  filter_upwards [hu,highProbability_atTop P (small_size ht hR (show 0 < d by unfold d; positivity))]
    with i hi hn p hp hb hc
  have hx : |p.1.1| ≤ R := (norm_fst_le _).trans ((norm_fst_le p).trans hb)
  have hy : |p.1.2| ≤ R := (norm_snd_le _).trans ((norm_fst_le p).trans hb)
  obtain ⟨ha,hd⟩ := hn _ _ hx hy
  have hq := pow_le_pow_left₀ (by unfold size; positivity)
    (hd.trans (min_le_right _ _)) 2
  rw [mul_pow,sq_sqrt (by positivity),sq_sqrt (by positivity),le_div_iff₀ hK] at hq
  apply (hi _ _ hp.1.1 hp.1.2 (ha.trans (min_le_left _ _))).trans_lt
  change endCost s t i.1 i.2 p.1.1 p.1.2 ≤ R at hc
  unfold endCost at hc
  linarith only [hR',he,hq,mul_le_mul_of_nonneg_left hc he'.le,
    mul_le_mul_of_nonneg_left hx he'.le,mul_le_mul_of_nonneg_left hy he'.le]

theorem fixed_window {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      let p := optimum s ht C i.1 i.2
      |actualFixed s t i.1 i.2 p.1.1 p.1.2 - fixedValue s t i.1 i.2 p.1.1 p.1.2| < ε := by
  apply bounded_optimum s ht C
  intro R hR
  filter_upwards [fixed_on_budget s ht C hR he] with i hi p hp hb hs hc
  exact hi p hp hb hc

end Asymptotics.FKMLTransition
