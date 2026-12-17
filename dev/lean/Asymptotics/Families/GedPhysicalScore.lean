module

public import Asymptotics.Families.GedPhysical
public import Asymptotics.Basic.ExtendedArgmax
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic
import all UnivariateML.Family.TwoPiece2SGED
import all UnivariateML.Family.TwoPieceSGED
import all UnivariateML.Generic.LocationScale

set_option linter.style.header false

/-! # Joint upper semicontinuity of the closed GED criterion

Write the score as the log height minus two-sided power penalties.
At the uniform face all penalties are dropped on covered observations.
If an observation is outside, its power diverges and the extended
criterion tends to minus infinity.

## Deviations

The skew ratio is fixed and the mean is either free or fixed at one half.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart

variable {n : ℕ} {r : ℝ} {held : Bool} {x : Fin n → ℝ} {p : Param}

theorem domain_lc (held : Bool) : IsLocallyClosed (domain held) := by
  have hm : IsClosed {p : Param | held = true → p.1.1 = 1/2} := by
    cases held
    · simp
    · simp only [forall_const]
      exact isClosed_eq (by fun_prop) continuous_const
  have ha : IsOpen {p : Param | 0 < p.1.2} := isOpen_lt continuous_const (by fun_prop)
  have hb : IsClosed {p : Param | 0 ≤ p.2} := isClosed_le continuous_const continuous_snd
  have hc : IsClosed {p : Param | p.2 ≤ 1} := isClosed_le continuous_snd continuous_const
  exact ha.isLocallyClosed.inter (hb.isLocallyClosed.inter (hc.inter hm).isLocallyClosed)

theorem domain_ne (held : Bool) : (domain held).Nonempty :=
  ⟨((1/2,1),1),one_pos,zero_le_one,le_rfl,fun _ ↦ rfl⟩

theorem feasible_measurable (held : Bool) (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × Param | feasible held z.1 z.2} := by
  have h : Measurable (fun z : (Fin n → ℝ) × Param ↦ z.2) := measurable_snd
  have hm : MeasurableSet (domain held) := by
    obtain ⟨U,Z,hU,hZ,he⟩ := domain_lc held
    rw [he]
    exact hU.measurableSet.inter hZ.measurableSet
  have ha := hm.preimage h
  unfold feasible
  rw [ofPred_and]
  apply MeasurableSet.inter ha
  simp only [imp_iff_not_or]
  rw [ofPred_or]
  apply MeasurableSet.union (measurableSet_eq_fun h.snd (measurable_const (a := (0:ℝ)))).compl
  rw [ofPred_forall]
  exact MeasurableSet.iInter fun i ↦ measurableSet_le (by fun_prop) (by fun_prop)

theorem score_measurable (r : ℝ) (n : ℕ) :
    Measurable (Function.uncurry (score (n := n) r)) := by
  have hh : Measurable halfExt := by
    unfold halfExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have hb : Measurable breadth := by unfold breadth; fun_prop
  have hj : Measurable (join r) := by unfold join; fun_prop
  unfold Function.uncurry score UnivariateML.TwoPiece2SGED.freeShapeLogLik
    UnivariateML.TwoPieceSGED.fixedSkewLogLik UnivariateML.LocationScale.logLik
  apply Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
  · apply Measurable.sub
    · apply Finset.measurable_fun_sum
      intro i _
      unfold UnivariateML.TwoPieceSGED.powerPenalty
      apply Measurable.sub (by fun_prop)
      apply Measurable.pow _ (by fun_prop)
      exact Measurable.div (by fun_prop)
        (Measurable.ite (measurableSet_lt (by fun_prop) measurable_const)
          measurable_const measurable_const)
    · exact Measurable.mul measurable_const
        (measurable_log.comp (measurable_Gamma.comp (by fun_prop)))
  · fun_prop

theorem score_perm (r : ℝ) (σ : Equiv.Perm (Fin n)) (x : Fin n → ℝ) (p : Param) :
    score r (x ∘ σ) p = score r x p := by
  unfold score UnivariateML.TwoPiece2SGED.freeShapeLogLik
    UnivariateML.TwoPieceSGED.fixedSkewLogLik UnivariateML.LocationScale.logLik
  split
  · congr 1
    exact Equiv.sum_comp σ (fun i ↦ -log (breadth p) -
      UnivariateML.TwoPieceSGED.powerPenalty (1 / p.2) r ((x i - join r p) / breadth p))
  · rfl

theorem win_perm (r : ℝ) (held : Bool) (σ : Equiv.Perm (Fin n)) (x : Fin n → ℝ) (p : Param) :
    win r held (x ∘ σ) p ↔ win r held x p := by
  have h (q : Param) : feasible held (x ∘ σ) q ↔ feasible held x q := by
    constructor
    · rintro ⟨ha,hb⟩
      refine ⟨ha,fun ht i ↦ ?_⟩
      obtain ⟨j,rfl⟩ := σ.surjective i
      exact hb ht j
    · exact fun hq ↦ ⟨hq.1,fun ht i ↦ hq.2 ht (σ i)⟩
  simp only [win,h,score_perm]

theorem half_pos {t : ℝ} (ht : 0 ≤ t) : 0 < halfExt t :=
  div_pos (Gamma_pos_of_pos (by positivity)) (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))

theorem breadth_pos (hp : p ∈ domain held) : 0 < breadth p :=
  mul_pos hp.1 (inv_pos.mpr (mul_pos two_pos (half_pos hp.2.1)))

theorem join_eq (r : ℝ) (hp : p ∈ domain held) :
    join r p = p.1.1 - (1 - 2*r) * p.1.2 / 2 := by
  unfold join breadth
  field_simp [(half_pos hp.2.1).ne']

noncomputable def factor (t : ℝ) := (2 * halfExt t)⁻¹ * Gamma (1+t)
noncomputable def cap (n : ℕ) (p : Param) := -(n : ℝ) * log (p.1.2 * factor p.2)
noncomputable def edge (r y : ℝ) (p : Param) := distance r (y - join r p) / breadth p

theorem factor_pos {t : ℝ} (ht : 0 ≤ t) : 0 < factor t :=
  mul_pos (inv_pos.mpr (mul_pos two_pos (half_pos ht))) (Gamma_pos_of_pos (by positivity))

theorem distance_nn (hr : r ∈ Ioo (0 : ℝ) 1) (u : ℝ) : 0 ≤ distance r u :=
  add_nonneg (div_nonneg (le_max_right _ _) hr.1.le)
    (div_nonneg (le_max_right _ _) (sub_nonneg.mpr hr.2.le))

theorem edge_nn (hr : r ∈ Ioo (0 : ℝ) 1) (hp : p ∈ domain held) (y : ℝ) : 0 ≤ edge r y p :=
  div_nonneg (distance_nn hr _) (breadth_pos hp).le

theorem score_eq (hr : r ∈ Ioo (0 : ℝ) 1) (hp : p ∈ domain held) (ht : 0 < p.2) :
    score r x p = cap n p - ∑ i, edge r (x i) p ^ (1/p.2) := by
  have hb := breadth_pos hp
  have he : 1 / (1 / p.2) = p.2 := by simp
  have hg : 0 < Gamma (1+p.2) := Gamma_pos_of_pos (by positivity)
  rw [score,ite_eq_left ht,as_ged_eq x (by positivity) hr hb,
    UnivariateML.TwoPieceGED.kernelLogLik,he]
  simp only [edge,sub_zero,abs_of_nonneg (distance_nn hr _)]
  rw [mul_assoc (2 : ℝ),log_mul two_ne_zero (mul_pos hb hg).ne',
    cap,factor,← mul_assoc p.1.2]
  unfold breadth
  ring

theorem score_hard (r : ℝ) (ht : p.2 = 0) : score r x p = cap n p := by
  norm_num [score,cap,factor,ht,halfExt,Gamma_one]

theorem hard_iff (hr : r ∈ Ioo (0 : ℝ) 1) (ht : p.2 = 0) (hp : p ∈ domain held)
    (y : ℝ) : edge r y p ≤ 1 ↔ |y - p.1.1| ≤ p.1.2 / 2 := by
  have h := breadth_pos hp
  have he : breadth p = p.1.2 := by norm_num [breadth,ht,halfExt,Gamma_one]
  rw [edge,div_le_iff₀ h,one_mul,he,abs_le]
  unfold distance
  have hj := join_eq r hp
  have hr' := sub_pos.mpr hr.2
  have hl := hr.1
  have hw := hp.1
  rcases le_total y (join r p) with hy|hy
  · rw [max_eq_left (by linarith),max_eq_right (by linarith),zero_div,add_zero,div_le_iff₀ hl]
    constructor
    · intro ha
      constructor <;> nlinarith
    · intro ha
      nlinarith [ha.1]
  · rw [max_eq_right (by linarith),max_eq_left (by linarith),zero_div,zero_add,div_le_iff₀ hr']
    constructor
    · intro ha
      constructor <;> nlinarith
    · intro ha
      nlinarith [ha.2]

theorem score_le (hr : r ∈ Ioo (0 : ℝ) 1) (hp : p ∈ domain held) :
    score r x p ≤ cap n p := by
  rcases hp.2.1.eq_or_lt with h|h
  · exact (score_hard r h.symm).le
  rw [score_eq hr hp h]
  exact sub_le_self _ (Finset.sum_nonneg fun i _ ↦ rpow_nonneg (edge_nn hr hp _) _)

theorem score_penalty (hr : r ∈ Ioo (0 : ℝ) 1) (hp : p ∈ domain held) (ht : 0 < p.2)
    (i : Fin n) : score r x p ≤ cap n p - edge r (x i) p ^ (1/p.2) := by
  rw [score_eq hr hp ht]
  exact sub_le_sub_left (Finset.single_le_sum
    (fun j _ ↦ rpow_nonneg (edge_nn hr hp (x j)) (1/p.2)) (Finset.mem_univ i)) _

private theorem gamma_cont {t : ℝ} (ht : 0 ≤ t) (k : ℝ) (hk : 0 ≤ k) :
    ContinuousAt (fun u ↦ Gamma (1+k*u)) t :=
  (hasDerivAt_Gamma_of_pos (show 0 < 1+k*t by positivity)).continuousAt.comp
    (f := fun u ↦ 1+k*u) (by fun_prop)

theorem half_cont {t : ℝ} (ht : 0 ≤ t) : ContinuousAt halfExt t := by
  have h := gamma_cont ht 1 zero_le_one
  simp only [one_mul] at h
  exact (gamma_cont ht 2 (by norm_num)).div (continuousAt_const.mul h)
    (mul_pos two_pos (Gamma_pos_of_pos (by positivity))).ne'

theorem factor_cont {t : ℝ} (ht : 0 ≤ t) : ContinuousAt factor t := by
  have h := gamma_cont ht 1 zero_le_one
  simp only [one_mul] at h
  exact ((continuousAt_const.mul (half_cont ht)).inv₀
    (mul_pos two_pos (half_pos ht)).ne').mul h

end Asymptotics.GedPhysical
