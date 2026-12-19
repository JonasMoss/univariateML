module

public import Asymptotics.Families.GB2CubicGlobal
public import Asymptotics.Basic.SigmaCompactSelection
import all Asymptotics.Families.GB2CubicProfile

set_option linter.style.header false

/-! # A measurable global fit at the double Pareto corner

Select a finite GB2 maximum whenever it exists, using only the first
n observations. Positive tail rates and reciprocal power are encoded
by their logarithms. The already established global attainment and
strict improvement imply that this choice maximizes over the closed
family with probability tending to one.

## Deviations

The rule takes centered log excesses. True rates enter only when
expressing its output in relative coordinates. On samples without
an attained finite maximum the output is arbitrary.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

abbrev Code := Regular × ℝ
def rates (c : Code) : Regular := (c.1.1,exp c.1.2.1,exp c.1.2.2)
def decode (A B : ℝ) (c : Code) : Triple × ℝ :=
  (relative A B c.1.1 (exp c.1.2.1) (exp c.1.2.2), exp c.2)

variable {n : ℕ}

def pad (x : Fin n → ℝ) (j : ℕ) := if h : j < n then x ⟨j,h⟩ else 0

def value (x : Fin n → ℝ) (c : Code) :=
  jointLog n (pad x) (exp c.2) (rates c)

private theorem continuous_value (n : ℕ) :
    Continuous (fun p : (Fin n → ℝ) × Code ↦ value p.1 p.2) := by
  have hp : Continuous (pad (n := n)) := by
    apply continuous_pi
    intro j
    by_cases hj : j < n
    · simpa [pad,hj] using (continuous_apply (⟨j,hj⟩ : Fin n) :
        Continuous (fun x : Fin n → ℝ ↦ x ⟨j,hj⟩))
    · simp [pad,hj,continuous_const]
  exact joint_cont n (x := fun p : (Fin n → ℝ) × Code ↦ pad p.1)
    (hp.comp continuous_fst) (u := fun p ↦ exp p.2.2)
    (p := fun p ↦ rates p.2) (by fun_prop) (by unfold rates; fun_prop)
    (fun _ ↦ (exp_pos _).le) (fun _ ↦ ⟨exp_pos _,exp_pos _⟩)

private theorem closed_graph {X Y : Type*} [TopologicalSpace X] [TopologicalSpace Y]
    {v : X → Y → ℝ} (hv : Continuous (fun p : X × Y ↦ v p.1 p.2)) :
    IsClosed {p : X × Y | ∀ b, v p.1 b ≤ v p.1 p.2} := by
  simp only [ofPred_forall]
  refine isClosed_iInter fun b ↦ isClosed_le ?_ hv
  have hb : Continuous (fun p : X × Y ↦ (p.1,b)) := continuous_fst.prodMk continuous_const
  exact hv.comp hb

theorem selector (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Code, Measurable f ∧
      ∀ x, (∃ c, ∀ b, value x b ≤ value x c) → ∀ b, value x b ≤ value x (f x) := by
  have hc := closed_graph (v := value) (continuous_value n)
  exact SigmaCompactSelection.selector
    (isSigmaCompact_univ.of_isClosed_subset hc (subset_univ _))

def fit (x : Fin n → ℝ) : Code := (selector n).choose x

theorem measurable_fit (n : ℕ) : Measurable (fit (n := n)) :=
  (selector n).choose_spec.1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

def observations (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (j : Fin n) :=
  s.obs j ω

def estimate (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) :=
  decode A B (fit (observations s n ω))

omit [IsProbabilityMeasure P] in
theorem estimate_meas (s : IIDSample P (law A B)) (n : ℕ) :
    AEMeasurable (estimate s n) P := by
  have hd : Continuous (decode A B) := by
    unfold decode relative
    apply Continuous.prodMk _ (by fun_prop)
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    apply continuous_pi
    intro j
    fin_cases j <;> simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.isValue,
      Fin.mk_one, Fin.reduceFinMk, Matrix.cons_val_one, Matrix.cons_val_zero,
      Matrix.cons_val] <;> fun_prop
  exact (hd.measurable.comp (measurable_fit n)).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable)

omit [IsProbabilityMeasure P] in
private theorem value_eq (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (c : Code) :
    value (observations s n ω) c = jointLog n (data s ω) (exp c.2) (rates c) := by
  unfold value jointLog
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  simp [pad,Finset.mem_range.mp hj,observations,data]

omit [IsProbabilityMeasure P] in
private theorem select_of_global (hA : 0 < A) (hB : 0 < B)
    {s : IIDSample P (law A B)} {ω : Ω} {z : Triple × ℝ}
    (hz : Global s n ω z) (ht : 0 < z.2) :
    Global s n ω (estimate s n ω) := by
  let x := observations s n ω
  let c : Code := ((z.1 0,log (A*z.1 1),log (B*z.1 2)),log z.2)
  have he : value x c = jointLog n (data s ω) z.2 (regular A B z.1) := by
    unfold x
    rw [value_eq]
    simp [rates,c,regular,exp_log ht,exp_log (mul_pos hA hz.1.1),exp_log (mul_pos hB hz.1.2)]
  have hm (b : Code) : value x b ≤ value x c := by
    rw [he]
    unfold x
    rw [value_eq]
    have h := hz.compare hA hB
      (relative_mem hA hB b.1.1 (exp_pos b.1.2.1) (exp_pos b.1.2.2)) (exp_pos b.2).le
    rw [relative_regular hA hB] at h
    exact h
  have hf : value x c ≤ value x (fit x) := (selector n).choose_spec.2 x ⟨c,hm⟩ c
  rw [he,value_eq] at hf
  refine ⟨relative_mem hA hB _ (exp_pos _) (exp_pos _),(exp_pos _).le,?_⟩
  intro D g hg hy
  apply (hz.2.2 D g hg hy).trans
  dsimp only [estimate,decode]
  rw [relative_regular hA hB]
  exact hf

theorem estimate_global (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∀ᶠ i in highProbability P, Global s i.1 i.2 (estimate s i.1 i.2) ∧
      0 < (estimate s i.1 i.2).2 := by
  filter_upwards [global_attainment hA hB s,global_positive hA hB s] with i hi hp
  obtain ⟨z,hz⟩ := hi
  exact ⟨select_of_global hA hB hz (hp z hz),exp_pos _⟩

/-- This includes every tied maximizer in the closed model, regardless
of the selector. The log densities agree as functions on the full support. -/
theorem all_winners (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∀ᶠ i in highProbability P, ∀ D g, GB2Normal.ClosedTrial D g →
      (∀ j : Fin i.1, s.obs j i.2 ∈ D) →
      jointLog i.1 (data s i.2) (estimate s i.1 i.2).2 (regular A B (estimate s i.1 i.2).1) ≤
        (∑ j ∈ Finset.range i.1, g (s.obs j i.2)) →
      D = univ ∧ ∃ z, Global s i.1 i.2 z ∧ 0 < z.2 ∧ g = model A B z.1 z.2 := by
  obtain ⟨η,hη,H⟩ := other_gap hA hB s
  filter_upwards [H,estimate_global hA hB s,global_positive hA hB s] with i hi hw hp
  intro D g hg hy hm
  rcases classify hA hB hg with he|⟨hd,q,hq,t,ht,rfl⟩
  · have h := hi D g hg he hy
    rw [mean_truth,empiricalMean,smul_eq_mul] at h
    have h₀ := hw.1.compare hA hB (show center ∈ fixedRateDomain from
      fixedTruth_mem (sharpModel A B)) le_rfl
    rw [regular_center] at h₀
    have hu := mul_le_mul_of_nonneg_left (h₀.trans hm) (by positivity : 0 ≤ (i.1:ℝ)⁻¹)
    exfalso
    linarith only [h,hη,hu]
  · have hz : Global s i.1 i.2 (q,t) :=
      ⟨hq,ht,fun _ _ hh hh' ↦ (hw.1.2.2 _ _ hh hh').trans hm⟩
    exact ⟨hd,(q,t),hz,hp _ hz,rfl⟩

def scaled (n : ℕ) (z : Triple × ℝ) :=
  (sqrt (n:ℝ) • (z.1-center),z.2 / step n)

open scoped ENNReal in
theorem tight_fit (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {z : ℕ → Ω → Triple × ℝ}
    (hz : ∀ᶠ i in highProbability P, Global s i.1 i.2 (z i.1 i.2)) :
    BoundedInProbability P (fun n ω ↦ scaled n (z n ω)) := by
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M,hM,h⟩ := global_rates hA hB s (W := 0) le_rfl hη'
  refine ⟨M,hM.le,?_⟩
  filter_upwards [h,(highProbability_iff.mp hz).eventually (gt_mem_nhds hη'),
    eventually_gt_atTop 0] with n hn hn' hpos
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  intro ω hw
  refine or_iff_not_imp_left.mpr fun hg ↦ ?_
  intro hwin
  obtain ⟨hq,ht⟩ := of_not_not hg _ (hwin.competes hA hB)
  change M < ‖scaled n (z n ω)‖ at hw
  apply hw.not_ge
  rw [scaled,Prod.norm_def,norm_smul,norm_of_nonneg (sqrt_nonneg _),
    Real.norm_eq_abs,abs_of_nonneg (div_nonneg hwin.2.1 (step_nonneg n))]
  exact max_le (by rw [mul_comm]; exact (le_div_iff₀ (by positivity)).mp hq)
    ((div_le_iff₀ (step_pos hpos)).mpr (ht.trans_eq (mul_comm _ _)))

theorem estimate_tight (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    BoundedInProbability P (fun n ω ↦ scaled n (estimate s n ω)) :=
  tight_fit hA hB s (z := estimate s) ((estimate_global hA hB s).mono fun _ h ↦ h.1)

end
end Asymptotics.GB2Cubic
end
