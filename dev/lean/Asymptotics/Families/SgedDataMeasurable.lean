module

public import Asymptotics.Families.SgedData
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic

set_option linter.style.header false

/-! # Observation and permutation properties of the free SGED fit

The score and report are measurable on the entire data and trial space.
A permutation leaves every trial value and the winning relation unchanged.

## Deviations

The measurable winning graph and choice of an optimizer also use upper
semicontinuity. No continuity at a hard contact is required here.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedData
open SgedFree Rate2EndpointCriterion Twopiece3SgedUniformChart

variable {n : ℕ}

theorem box_lc (n : ℕ) : IsLocallyClosed (box n) := by
  have a : IsClosed {x : Trial | x.2.1 ∈ Icc (0 : ℝ) 1} :=
    isClosed_Icc.preimage (by fun_prop)
  have b : IsClosed {x : Trial | x.2.2 ∈ Icc (0 : ℝ) n} :=
    isClosed_Icc.preimage (by fun_prop)
  have c : IsOpen {x : Trial | 0 < width n x} :=
    isOpen_lt continuous_const (by unfold width totalWidth; fun_prop)
  exact a.isLocallyClosed.inter (b.isLocallyClosed.inter c.isLocallyClosed)

theorem box_sigma (n : ℕ) : IsSigmaCompact (box n) := by
  let := (box_lc n).locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

theorem box_ne (n : ℕ) : (box n).Nonempty :=
  ⟨((0,0),0,0), by simp [box, width, totalWidth]⟩

private theorem covered_meas (n : ℕ) (b : Bool) {r d : Trial → ℝ}
    (hr : Measurable r) (hd : Measurable d) :
    MeasurableSet {z : (Fin n → ℝ) × Trial | covered z.1 b (r z.2) (d z.2) z.2.2.2} := by
  simp only [covered, imp_iff_not_or, ofPred_or, ofPred_forall]
  refine MeasurableSet.union (measurableSet_eq_fun (by fun_prop) measurable_const).compl
    (MeasurableSet.iInter fun i ↦ measurableSet_le measurable_const ?_)
  cases b <;> simp only [depth, Bool.false_eq_true, ↓reduceIte] <;> fun_prop

theorem feasible_meas (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × Trial | feasible z.1 z.2} := by
  simp only [feasible, ofPred_and]
  have hm : MeasurableSet (box n) := by
    obtain ⟨U,Z,hU,hZ,he⟩ := box_lc n
    rw [he]
    exact hU.measurableSet.inter hZ.measurableSet
  exact (hm.preimage (measurable_snd (α := Fin n → ℝ))).inter
    ((covered_meas n true (r := fun x ↦ x.2.1) (d := fun x ↦ x.1.1)
        (by fun_prop) (by fun_prop)).inter
      (covered_meas n false (r := fun x ↦ 1-x.2.1) (d := fun x ↦ x.1.2)
        (by fun_prop) (by fun_prop)))

private theorem charge_meas (n : ℕ) (b : Bool) {r d : Trial → ℝ}
    (hr : Measurable r) (hd : Measurable d) :
    Measurable (fun z : (Fin n → ℝ) × Trial ↦
      charge z.1 b (r z.2) (width n z.2) (d z.2) z.2.2.2) := by
  unfold charge
  refine Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
    measurable_const (Finset.measurable_fun_sum _ fun i _ ↦ ?_)
  cases b <;> simp only [depth, Bool.false_eq_true, ↓reduceIte, width, totalWidth, edgePower] <;>
    fun_prop

theorem ll_meas (n : ℕ) : Measurable (Function.uncurry (ll (n := n))) := by
  have hh : Measurable (height n) := by
    unfold height BhattExperiment.drift Twopiece4GedProfilePath.gammaTerm
    exact Measurable.add (by fun_prop)
      (measurable_const.mul (measurable_log.comp (measurable_Gamma.comp (by fun_prop))))
  exact (hh.comp measurable_snd).sub
    ((charge_meas n true (r := fun x ↦ x.2.1) (d := fun x ↦ x.1.1)
      (by fun_prop) (by fun_prop)).add
    (charge_meas n false (r := fun x ↦ 1-x.2.1) (d := fun x ↦ x.1.2)
      (by fun_prop) (by fun_prop)))

theorem value_meas (n : ℕ) : Measurable (Function.uncurry (value (n := n))) :=
  Measurable.ite (feasible_meas n) (continuous_coe_real_ereal.measurable.comp (ll_meas n))
    measurable_const

theorem summary_meas (n : ℕ) : Measurable (Function.uncurry (summary (n := n))) := by
  have hh : Measurable halfExt := by
    unfold halfExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have hs : Measurable secondExt := by
    unfold secondExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have ht : Measurable temps := by unfold temps; fun_prop
  have hf : Measurable flags := by
    unfold flags
    exact (Measurable.ite (measurableSet_eq_fun measurable_fst measurable_const)
      measurable_const measurable_const).prodMk
      (Measurable.ite (measurableSet_eq_fun measurable_snd measurable_const)
        measurable_const measurable_const)
  refine (measurable_snd.fst.prodMk (ht.comp measurable_snd)).prodMk
    ((hf.comp (ht.comp measurable_snd)).prodMk ((ll_meas n).prodMk ?_))
  unfold SgedFreeMoments.report SgedFreeMoments.mean SgedFreeMoments.sd
    Rate2EndpointCriterion.join totalWidth varianceExt
  fun_prop

theorem ll_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    ll (y ∘ σ) x = ll y x := by
  have h (b : Bool) (r W d t : ℝ) : charge (y ∘ σ) b r W d t = charge y b r W d t := by
    unfold charge
    split
    · rfl
    · exact Equiv.sum_comp σ (fun i ↦ edgePower n (r*W) d t (depth b n (y i)))
  rw [ll,ll,h,h]

theorem summary_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    summary (y ∘ σ) x = summary y x := by rw [summary,summary,ll_perm]

theorem win_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    win (y ∘ σ) x ↔ win y x := by
  have hf (q : Trial) : feasible (y ∘ σ) q ↔ feasible y q := by
    have h (b : Bool) (r d t : ℝ) : covered (y ∘ σ) b r d t ↔ covered y b r d t := by
      exact imp_congr_right fun _ ↦ (σ.surjective.forall
        (p := fun i ↦ 0 ≤ depth b n (y i) + d)).symm
    rw [feasible,feasible,h,h]
  have he : value (y ∘ σ) = value y := by
    funext q
    by_cases h : feasible y q
    · rw [value,value,ite_eq_left ((hf q).mpr h),ite_eq_left h,ll_perm]
    · rw [value,value,ite_eq_right (mt (hf q).mp h),ite_eq_right h]
  rw [win,win,he,hf]

end Asymptotics.SgedData
