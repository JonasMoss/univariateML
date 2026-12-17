module
public import Asymptotics.Families.DPKnot
public import Asymptotics.Families.Twopiece4GedPathLaw
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import TauCeti.Probability.Independence.InfinitePi
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-!
# Double Pareto, measurable and almost surely strict knot selection

Ties with any earlier rank force the next independent spacing to take
one of two values determined by its predecessors. This avoids
differentiating the square root at zero.

## Deviations

The experiments are expressed in independent exponential spacings.
The conversion from the original sample and the independent regular
score require separate arguments.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real Set
namespace Asymptotics.DPKnot
open Twopiece4UniformSoftmin Twopiece4GedPathLaw

/-- The next exponential spacing misses every measurable prediction made
from the preceding spacings. -/
theorem ae_prediction_ne (k : ℕ) (F : (ℕ → ℝ) → ℝ)
    (hf : Measurable F)
    (hd : ∀ x y : ℕ → ℝ, (∀ i < k, x i = y i) → F x = F y) :
    ∀ᵐ e ∂stdExpSpace, F e ≠ e k := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let _ : NullSingletonClass (expMeasure 1) := by
    rw [TauCeti.Probability.expMeasure_eq_withDensity]
    infer_instance
  let P := (Measure.infinitePi (fun _ : ℕ ↦ expMeasure 1))
  let _ : IsProbabilityMeasure P := by unfold P; infer_instance
  let S := Set.Iio k
  let T := ({k} : Set ℕ)
  let ext (u : S → ℝ) (i : ℕ) := if h : i < k then u ⟨i,h⟩ else 0
  have hm : Measurable ext := by
    apply Measurable.of_eval
    intro i
    by_cases hi : i < k
    · simpa only [ext, dite_eq_left hi] using (measurable_pi_apply (X := fun _ : S ↦ ℝ) ⟨i,hi⟩)
    · simp only [ext, dite_eq_right hi]
      exact measurable_const
  have heq : (fun e : ℕ → ℝ ↦ F (ext (S.domRestrict e))) = F := by
    funext e
    apply hd
    intro i hi
    simp [ext,hi,Set.domRestrict]
  have hdisj : Disjoint S T := by simp [S,T]
  have hI : IndepFun F (fun e : ℕ → ℝ ↦ e k) P := by
    have h₀ := TauCeti.Probability.indepFun_domRestrict_infinitePi
      (fun _ : ℕ ↦ expMeasure 1) hdisj
    rw [← heq]
    exact h₀.comp (hf.comp hm) (measurable_pi_apply (⟨k,by simp [T]⟩ : T))
  have hk : Measurable (fun e : ℕ → ℝ ↦ e k) := measurable_pi_apply k
  have hmap := hI.map_prod_eq_prod_map_map hf.aemeasurable hk.aemeasurable
  have hμ : P.map (fun e : ℕ → ℝ ↦ e k) = expMeasure 1 := by
    unfold P
    rw [Measure.infinitePi_map_eval]
  rw [hμ] at hmap
  have ha : ∀ᵐ z : ℝ × ℝ ∂(P.map F).prod (expMeasure 1), z.1 ≠ z.2 := by
    apply (Measure.ae_prod_iff_ae_ae
      ((measurableSet_eq_fun measurable_fst measurable_snd).compl)).mpr
    exact ae_of_all _ fun a ↦ ((expMeasure 1).ae_ne a).mono fun _ hb ↦ hb.symm
  rw [← hmap] at ha
  rw [stdExpSpace_def]
  exact ae_of_ae_map (hf.prodMk hk).aemeasurable ha

@[fun_prop] theorem measurable_mass (m : ℕ) : Measurable (fun e ↦ mass e m) := by
  unfold mass
  exact Finset.measurable_fun_sum _ fun i _ ↦ measurable_pi_apply i

@[fun_prop] theorem measurable_first (m : ℕ) : Measurable (fun e ↦ first e m) := by
  unfold first
  exact Finset.measurable_fun_sum _ fun i _ ↦ measurable_const.mul (measurable_pi_apply i)

@[fun_prop] theorem measurable_gain (m : ℕ) : Measurable (fun e ↦ gain e m) :=
  (measurable_mass m).sub (measurable_const.mul (measurable_first m).sqrt)

theorem prefix_eq {k m : ℕ} {e f : ℕ → ℝ} (he : ∀ i < k, e i = f i) (hm : m ≤ k) :
    mass e m = mass f m ∧ first e m = first f m ∧ gain e m = gain f m := by
  have h₁ : mass e m = mass f m := Finset.sum_congr rfl fun i hi ↦
    he i ((Finset.mem_range.mp hi).trans_le hm)
  have h₂ : first e m = first f m := Finset.sum_congr rfl fun i hi ↦
    congrArg ((i + 1 : ℝ) * ·) (he i ((Finset.mem_range.mp hi).trans_le hm))
  exact ⟨h₁,h₂,by rw [gain,gain,h₁,h₂]⟩

/-- Completing the square, a tie forces a specified squared deviation. -/
theorem tie_sq (e : ℕ → ℝ) (he : ∀ i, 0 < e i) (k m : ℕ)
    (ht : gain e (k + 1) = gain e m) :
    let b := mass e k - gain e m
    let c := 2 * ((k : ℝ) + 1) - b
    (e k - c) ^ 2 = c ^ 2 - b ^ 2 + 4 * first e k := by
  have ha : 0 ≤ first e k := Finset.sum_nonneg fun i _ ↦
    mul_nonneg (by positivity) (he i).le
  have h₁ : mass e (k + 1) = mass e k + e k := Finset.sum_range_succ _ _
  have h₂ : first e (k + 1) = first e k + (k + 1 : ℝ) * e k := Finset.sum_range_succ _ _
  have h₃ : (mass e k - gain e m + e k) ^ 2 =
      4 * (first e k + (k + 1 : ℝ) * e k) := by
    rw [gain, h₁, h₂] at ht
    rw [show mass e k - gain e m + e k =
      2 * sqrt (first e k + (k + 1 : ℝ) * e k) by linarith, mul_pow,
      sq_sqrt (by have := he k; positivity)]
    ring
  dsimp
  linarith

theorem ae_no_tie (k m : ℕ) (hm : m ≤ k) :
    ∀ᵐ e ∂stdExpSpace, gain e (k + 1) ≠ gain e m := by
  let b (e : ℕ → ℝ) := mass e k - gain e m
  let c (e : ℕ → ℝ) := 2 * ((k : ℝ) + 1) - b e
  let r (e : ℕ → ℝ) := sqrt (c e ^ 2 - b e ^ 2 + 4 * first e k)
  have hb : Measurable b := (measurable_mass k).sub (measurable_gain m)
  have hc : Measurable c := measurable_const.sub hb
  have hr : Measurable r := by unfold r; fun_prop
  have hp (e f : ℕ → ℝ) (h : ∀ i < k, e i = f i) : c e = c f ∧ r e = r f := by
    obtain ⟨h₁,h₂,_⟩ := prefix_eq h (le_refl k)
    have h₃ := (prefix_eq h hm).2.2
    simp [r,c,b,h₁,h₂,h₃]
  have hl := ae_prediction_ne k (fun e ↦ c e - r e) (hc.sub hr)
    (fun e f h ↦ by rw [(hp e f h).1, (hp e f h).2])
  have hu := ae_prediction_ne k (fun e ↦ c e + r e) (hc.add hr)
    (fun e f h ↦ by rw [(hp e f h).1, (hp e f h).2])
  filter_upwards [hl,hu,raw_positive] with e he₁ he₂ he ht
  have h : r e = |e k - c e| := by
    unfold r
    rw [← tie_sq e he k m ht, sqrt_sq_eq_abs]
  rcases le_total (c e) (e k) with ha | ha
  · rw [abs_of_nonneg (sub_nonneg.mpr ha)] at h
    exact he₂ (by linarith)
  · rw [abs_of_nonpos (sub_nonpos.mpr ha)] at h
    exact he₁ (by linarith)

/-- Simultaneous comparison of the full countable family. -/
theorem ae_injective_gain : ∀ᵐ e ∂stdExpSpace, Function.Injective (gain e) := by
  have ha : ∀ᵐ e ∂stdExpSpace, ∀ k m : ℕ, m ≤ k → gain e (k + 1) ≠ gain e m := by
    apply ae_all_iff.mpr
    intro k
    apply ae_all_iff.mpr
    intro m
    by_cases h : m ≤ k
    · exact (ae_no_tie k m h).mono fun _ hx _ ↦ hx
    · simp [h]
  filter_upwards [ha] with e he m n ht
  rcases lt_trichotomy m n with hm | hm | hm
  · cases n with
    | zero => omega
    | succ k => exact (he k m (by omega) ht.symm).elim
  · exact hm
  · cases m with
    | zero => omega
    | succ k => exact (he k n (by omega) ht).elim

theorem ae_mass : ∀ᵐ e ∂stdExpSpace,
    Tendsto (fun m ↦ mass e m / (m : ℝ)) atTop (𝓝 1) := by
  filter_upwards [offset_average_ae,raw_positive] with e h he
  have hh (i : ℕ) : offset e i = mass e i := by
    apply Finset.sum_congr rfl
    intro j _
    rw [stdPoissonInterarrival_def, ite_eq_left (he j), Real.coe_toNNReal _ (he j).le]
  simpa only [hh] using h

#print axioms ae_injective_gain

/-! ### Measurable knot rules -/

def Wins (S : Set ℕ) (v : ℕ → ℝ) (k : ℕ) := k ∈ S ∧ ∀ m ∈ S, v m ≤ v k

theorem eligible (S : Set ℕ) (v : ℕ → ℝ) :
    ∃ k, Wins S v k ∨ ¬∃ m, Wins S v m := by
  by_cases h : ∃ m, Wins S v m
  · exact h.imp fun _ hm ↦ Or.inl hm
  · exact ⟨0,Or.inr h⟩

/-- First maximizing rank, defaulting to zero if no maximum exists. -/
noncomputable def pick (S : Set ℕ) (v : ℕ → ℝ) : ℕ := by
  classical
  exact Nat.find (eligible S v)

theorem pick_wins {S : Set ℕ} {v : ℕ → ℝ} (h : ∃ m, Wins S v m) :
    Wins S v (pick S v) := by
  classical
  exact (Nat.find_spec (eligible S v)).resolve_right (not_not.mpr h)

theorem measurable_pick {Ω : Type*} [MeasurableSpace Ω] (S : Set ℕ)
    {v : Ω → ℕ → ℝ} (hv : ∀ m, Measurable (fun ω ↦ v ω m)) :
    Measurable (fun ω ↦ pick S (v ω)) := by
  classical
  have hw (k) : MeasurableSet {ω | Wins S (v ω) k} := by
    unfold Wins
    rw [ofPred_and, ofPred_forall]
    refine (MeasurableSet.const _).inter (MeasurableSet.iInter fun m ↦ ?_)
    by_cases hm : m ∈ S
    · simpa only [hm, true_implies] using measurableSet_le (hv m) (hv k)
    · simp [hm]
  apply measurable_find (fun ω ↦ eligible S (v ω))
  intro k
  change MeasurableSet ({ω | Wins S (v ω) k} ∪ {ω | ∃ m, Wins S (v ω) m}ᶜ)
  rw [ofPred_exists]
  exact (hw k).union (MeasurableSet.iUnion hw).compl

noncomputable def winner (e : ℕ → ℝ) := pick univ (gain e)

theorem measurable_winner : Measurable winner :=
  measurable_pick (v := gain) univ measurable_gain

theorem ae_winner_strict : ∀ᵐ e ∂stdExpSpace,
    ∀ m, m ≠ winner e → gain e m < gain e (winner e) := by
  filter_upwards [ae_injective_gain,ae_mass] with e hin h
  obtain ⟨M,hM⟩ := gain_attains h
  have hw : Wins univ (gain e) (winner e) := pick_wins
    ⟨M,mem_univ _, fun m _ ↦ hM m⟩
  exact fun m hm ↦ lt_of_le_of_ne (hw.2 m (mem_univ _)) (hin.ne hm)

theorem ae_winner_ne_one : ∀ᵐ e ∂stdExpSpace, winner e ≠ 1 := by
  filter_upwards [ae_winner_strict,raw_positive] with e h he hw
  rw [hw] at h
  rcases second_knot_loses (he 0) (he 1) with h₁ | h₂
  · exact (h 0 (by decide)).not_ge h₁.le
  · exact (h 2 (by decide)).not_ge h₂.le

noncomputable def finitePick (v : (ℕ → ℝ) → ℕ → ℕ → ℝ) (n : ℕ) (e : ℕ → ℝ) :=
  pick (Set.Iic n) (v e n)

theorem finite_pick_wins (v : (ℕ → ℝ) → ℕ → ℕ → ℝ) (n : ℕ) (e : ℕ → ℝ) :
    finitePick v n e ≤ n ∧ ∀ m ≤ n, v e n m ≤ v e n (finitePick v n e) := by
  obtain ⟨k,hk,ht⟩ := (Finset.range (n + 1)).exists_max_image (v e n)
    ⟨0,Finset.mem_range.mpr (Nat.succ_pos n)⟩
  apply pick_wins (S := Iic n) (v := v e n)
  exact ⟨k, Nat.lt_succ_iff.mp (Finset.mem_range.mp hk),
    fun m hm ↦ ht m (Finset.mem_range.mpr (Nat.lt_succ_iff.mpr hm))⟩

/-- Tail after the initial arrival. -/
def spacings (w : ℕ → ℝ) (i : ℕ) := w (i + 1)

theorem measurable_spacings : Measurable spacings :=
  Measurable.of_eval fun i ↦ measurable_pi_apply (i + 1)

theorem spacings_law : stdExpSpace.map spacings = stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  rw [stdExpSpace_def]
  exact Measure.map_infinitePi_infinitePi_of_inj
    (show Function.Injective (fun i : ℕ ↦ i + 1) from fun _ _ h ↦ Nat.add_right_cancel h)

abbrev Report := ℕ × ℝ × ℝ × ℝ

noncomputable def limitReport (w : ℕ → ℝ) : Report :=
  let e := spacings w
  let M := winner e
  (M, w 0 + mass e M, sqrt (first e M), gain e M)

noncomputable def trialReports (w : ℕ → ℝ) (n f g : ℕ) : Report × Report :=
  let e := spacings w
  (report e (w 0) (freeWidth e) (freeGain e) n f, report e (w 0) (heldWidth e) (heldScore e) n g)

/-- The null set does not depend on the maximizing choices. -/
theorem ae_joint_recovery :
    ∀ᵐ w ∂stdExpSpace, ∀ f g : ℕ → ℕ,
      (∀ n, f n ≤ n ∧ ∀ m ≤ n, freeScore (spacings w) n m ≤ freeScore (spacings w) n (f n)) →
      (∀ n, g n ≤ n ∧ ∀ m ≤ n, heldScore (spacings w) n m ≤ heldScore (spacings w) n (g n)) →
      Tendsto (fun n ↦ trialReports w n (f n) (g n)) atTop
        (𝓝 (limitReport w,limitReport w)) := by
  have h := raw_positive.and (ae_mass.and ae_winner_strict)
  rw [← spacings_law] at h
  filter_upwards [ae_of_ae_map measurable_spacings.aemeasurable h] with w hw
  exact joint_recovery (fun i ↦ (hw.1 i).le) hw.2.1 hw.2.2 (w 0)

#print axioms ae_joint_recovery
#print axioms measurable_winner

/-! ### Measurability of the reports and convergence in law -/

theorem measurable_by_index {Ω α : Type*} [MeasurableSpace Ω] [MeasurableSpace α]
    {f : Ω → ℕ → α} (hf : ∀ m, Measurable (fun ω ↦ f ω m)) {k : Ω → ℕ}
    (hk : Measurable k) : Measurable (fun ω ↦ f ω (k ω)) := by
  have h : Measurable (fun p : Ω × ℕ ↦ f p.1 p.2) :=
    measurable_from_prod_countable_left hf
  exact h.comp (measurable_id.prodMk hk)

@[fun_prop] theorem measurable_left (n m : ℕ) : Measurable (fun e ↦ left e n m) := by
  unfold left
  exact Finset.measurable_fun_sum _ fun i _ ↦
    (measurable_const.mul (measurable_pi_apply i)).div_const _

@[fun_prop] theorem measurable_freeScore (n m : ℕ) :
    Measurable (fun e ↦ freeScore e n m) := by unfold freeScore; fun_prop

@[fun_prop] theorem measurable_heldScore (n m : ℕ) :
    Measurable (fun e ↦ heldScore e n m) := by
  unfold heldScore heldWidth
  dsimp
  fun_prop

@[fun_prop] theorem measurable_freeWidth (n m : ℕ) :
    Measurable (fun e ↦ freeWidth e n m) := by unfold freeWidth; fun_prop

@[fun_prop] theorem measurable_freeGain (n m : ℕ) :
    Measurable (fun e ↦ freeGain e n m) := by unfold freeGain; fun_prop

@[fun_prop] theorem measurable_heldWidth (n m : ℕ) :
    Measurable (fun e ↦ heldWidth e n m) := by unfold heldWidth; dsimp; fun_prop

theorem measurable_limitReport : Measurable limitReport := by
  apply measurable_by_index (f := fun w m ↦ (m,w 0 + mass (spacings w) m,
    sqrt (first (spacings w) m), gain (spacings w) m))
    _ (measurable_winner.comp measurable_spacings)
  intro m
  have hs := measurable_spacings
  fun_prop

theorem measurable_trialReports (n : ℕ) {f g : (ℕ → ℝ) → ℕ}
    (hf : Measurable f) (hg : Measurable g) :
    Measurable (fun w ↦ trialReports w n (f w) (g w)) := by
  have hs := measurable_spacings
  apply Measurable.prodMk
  · refine measurable_by_index (f := fun w m ↦ report (spacings w) (w 0)
      (freeWidth (spacings w)) (freeGain (spacings w)) n m) ?_ hf
    intro m
    unfold report
    fun_prop
  · refine measurable_by_index (f := fun w m ↦ report (spacings w) (w 0)
      (heldWidth (spacings w)) (heldScore (spacings w)) n m) ?_ hg
    intro m
    unfold report
    fun_prop

noncomputable def sampleReports (n : ℕ) (w : ℕ → ℝ) : Report × Report :=
  trialReports w n (finitePick freeScore n (spacings w)) (finitePick heldScore n (spacings w))

theorem measurable_sampleReports (n : ℕ) : Measurable (sampleReports n) :=
  measurable_trialReports n
    ((measurable_pick _ (v := fun e ↦ freeScore e n) (measurable_freeScore n)).comp
      measurable_spacings)
    ((measurable_pick _ (v := fun e ↦ heldScore e n) (measurable_heldScore n)).comp
      measurable_spacings)

/-- Joint convergence of both knot experiments with the same limiting
rank, signed endpoint, inverse escaping rate and log gain. -/
theorem spacing_law :
    TendstoInDistribution sampleReports atTop (fun w ↦ (limitReport w,limitReport w))
      (fun _ ↦ stdExpSpace) stdExpSpace := by
  apply tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (measurable_sampleReports n).aemeasurable)
    (measurable_limitReport.prodMk measurable_limitReport).aemeasurable
  filter_upwards [ae_joint_recovery] with w hw
  exact hw _ _ (fun n ↦ finite_pick_wins freeScore n (spacings w))
    (fun n ↦ finite_pick_wins heldScore n (spacings w))

#print axioms spacing_law

end Asymptotics.DPKnot
