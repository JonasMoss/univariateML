module

public import PaperLib.Probability.FunctionalLimit.HalfLineDonsker
public import TauCeti.Probability.Distributions.Exponential.Basic
public import TauCeti.Probability.Distributions.Poisson.Basic
public import TauCeti.Probability.Renewal.Exponential.Basic

import PaperLib.Probability.FunctionalLimit.MaximalInequality
import TauCeti.Probability.Independence.InfinitePi
import TauCeti.Probability.Renewal.Exponential.Independence
import TauCeti.Probability.Renewal.Restart.Exponential

/-!
# Canonical Unit-Rate Poisson Counting Process, Law of Large Numbers, and Functional CLT

This module constructs the canonical unit-rate Poisson counting process on the infinite product
exponential space `(ℕ → ℝ, Measure.infinitePi (fun _ ↦ expMeasure 1))` and proves its distributional
properties, laws of large numbers, and functional central limit theorem in `SkorokhodSpace ℝ`:

1. **Canonical exponential space and unit-rate Poisson process**: `stdExpSpace`,
   `stdPoissonInterarrival`, `stdPoissonProcess`, Poisson one-dimensional and increment laws
   (`hasLaw_stdPoissonProcess`, `hasLaw_sub_stdPoissonProcess`), and independent increments
   (`hasIndepIncrements_stdPoissonProcess`, `indepFun_stdPoissonProcess_increments`).
2. **Strong and compact-uniform laws of large numbers**: `ae_tendsto_stdPoissonProcess_div` and
   `tendstoInMeasure_sup_abs_stdPoissonProcess_div`.
3. **Poisson functional central limit theorem**: `stdPoissonScaledCadlag` and
   `tendstoInDistribution_stdPoissonScaledCadlag` proving weak convergence in `SkorokhodSpace ℝ`
   to `SkorokhodSpace.ofContinuous ∘ gluedWienerPath`, together with the active witness
   `exists_stdPoisson_fclt_and_lln_witness`.

## Main declarations

* `ProbabilityTheory.stdExpSpace`, `ProbabilityTheory.isProbabilityMeasure_stdExpSpace`,
  `ProbabilityTheory.stdPoissonInterarrival`, `ProbabilityTheory.stdPoissonProcess`
* `ProbabilityTheory.hasLaw_stdPoissonProcess`, `ProbabilityTheory.hasLaw_sub_stdPoissonProcess`,
  `ProbabilityTheory.hasIndepIncrements_stdPoissonProcess`,
  `ProbabilityTheory.indepFun_stdPoissonProcess_increments`
* `ProbabilityTheory.ae_tendsto_stdPoissonProcess_div`,
  `ProbabilityTheory.tendstoInMeasure_sup_abs_stdPoissonProcess_div`
* `ProbabilityTheory.isCadlag_stdPoissonScaledCadlag`,
  `ProbabilityTheory.stdPoissonScaledCadlag`,
  `ProbabilityTheory.measurable_stdPoissonScaledCadlag`,
  `ProbabilityTheory.tendstoInDistribution_stdPoissonScaledCadlag`,
  `ProbabilityTheory.exists_stdPoisson_fclt_and_lln_witness`
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### 1. Canonical Unit-Rate Poisson Counting Process, SLLN, and FCLT -/

section PoissonProcessAndFCLT

/-- Canonical probability space `(ℕ → ℝ, Measure.infinitePi (fun _ ↦ expMeasure 1))`. -/
def stdExpSpace : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ expMeasure 1

theorem stdExpSpace_def : stdExpSpace = Measure.infinitePi fun _ : ℕ ↦ expMeasure 1 := by rfl

/-- The canonical infinite product exponential measure `stdExpSpace` is a probability measure. -/
instance isProbabilityMeasure_stdExpSpace : IsProbabilityMeasure stdExpSpace := by
  have : IsProbabilityMeasure (expMeasure 1) := isProbabilityMeasure_expMeasure one_pos
  rw [stdExpSpace_def]; infer_instance

/-- Strictly positive interarrival times `ℝ≥0` extracted from `ω : ℕ → ℝ`. -/
def stdPoissonInterarrival (n : ℕ) (ω : ℕ → ℝ) : ℝ≥0 :=
  if 0 < ω n then Real.toNNReal (ω n) else 1

theorem stdPoissonInterarrival_def (n : ℕ) (ω : ℕ → ℝ) :
    stdPoissonInterarrival n ω = if 0 < ω n then Real.toNNReal (ω n) else 1 := by rfl

/-- Every canonical interarrival time `stdPoissonInterarrival n ω` is strictly positive. -/
theorem stdPoissonInterarrival_pos (n : ℕ) (ω : ℕ → ℝ) : 0 < stdPoissonInterarrival n ω := by
  rw [stdPoissonInterarrival_def]; split_ifs with h
  · exact Real.toNNReal_pos.mpr h
  · exact zero_lt_one

/-- Measurability of the `n`-th canonical Poisson interarrival time. -/
@[fun_prop]
theorem measurable_stdPoissonInterarrival (n : ℕ) : Measurable (stdPoissonInterarrival n) :=
  Measurable.ite (measurableSet_lt measurable_const (measurable_pi_apply n))
    (measurable_real_toNNReal.comp (measurable_pi_apply n)) measurable_const

/-- The canonical interarrival times `(stdPoissonInterarrival n)_{n ≥ 0}` are mutually independent
under `stdExpSpace`. -/
theorem iIndepFun_stdPoissonInterarrival : iIndepFun stdPoissonInterarrival stdExpSpace := by
  have : IsProbabilityMeasure (expMeasure 1) := isProbabilityMeasure_expMeasure one_pos
  let f (_ : ℕ) (x : ℝ) : ℝ≥0 := if 0 < x then Real.toNNReal x else 1
  exact (TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ expMeasure 1).comp f fun _ ↦
    Measurable.ite (measurableSet_lt measurable_const measurable_id)
      measurable_real_toNNReal measurable_const

/-- Each coerced interarrival time `(stdPoissonInterarrival n · : ℝ)` has law `expMeasure 1` under
`stdExpSpace`. -/
theorem hasLaw_stdPoissonInterarrival (n : ℕ) :
    HasLaw (fun ω ↦ (stdPoissonInterarrival n ω : ℝ)) (expMeasure 1) stdExpSpace := by
  have : IsProbabilityMeasure (expMeasure 1) := isProbabilityMeasure_expMeasure one_pos
  have hmp := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) n).hasLaw
  refine hmp.congr ?_
  filter_upwards [TauCeti.Probability.ae_pos_of_hasLaw_expMeasure hmp] with ω hω
  change (stdPoissonInterarrival n ω : ℝ) = ω n
  simp only [stdPoissonInterarrival_def, hω, ↓reduceIte, Real.coe_toNNReal _ hω.le]

/-- Canonical standard unit-rate Poisson counting process `𝒩 t ω` on `ℝ≥0`. -/
def stdPoissonProcess (t : ℝ≥0) (ω : ℕ → ℝ) : ℕ :=
  TauCeti.Probability.renewalCountNat stdPoissonInterarrival t ω

theorem stdPoissonProcess_def (t : ℝ≥0) (ω : ℕ → ℝ) :
    stdPoissonProcess t ω = TauCeti.Probability.renewalCountNat stdPoissonInterarrival t ω := by
  rfl

/-- The canonical unit-rate Poisson counting process starts at `0` at time `t = 0`. -/
@[simp, grind =]
theorem stdPoissonProcess_zero (ω : ℕ → ℝ) : stdPoissonProcess 0 ω = 0 := by
  rw [stdPoissonProcess_def]
  by_cases hω : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n ω)
      atTop atTop
  · refine (TauCeti.Probability.renewalCountNat_eq_iff hω).mpr ⟨?_, ?_⟩
    · simp [TauCeti.Probability.arrival_def]
    · simpa [TauCeti.Probability.arrival_def] using stdPoissonInterarrival_pos 0 ω
  · exact TauCeti.Probability.renewalCountNat_eq_zero_of_not_tendsto _ hω 0

/-- Every sample path `t ↦ stdPoissonProcess t ω` is nondecreasing. -/
theorem monotone_stdPoissonProcess (ω : ℕ → ℝ) :
    Monotone (fun t : ℝ≥0 ↦ stdPoissonProcess t ω) :=
  TauCeti.Probability.monotone_renewalCountNat stdPoissonInterarrival ω

/-- Every sample path `t ↦ stdPoissonProcess t ω` is right-continuous. -/
theorem isRightContinuous_stdPoissonProcess (ω : ℕ → ℝ) :
    IsRightContinuous (fun t : ℝ≥0 ↦ stdPoissonProcess t ω) := fun t ↦
  (TauCeti.Probability.continuousWithinAt_renewalCountNat_Ici stdPoissonInterarrival t ω).mono
    Ioi_subset_Ici_self

/-- Measurability of the canonical Poisson count `stdPoissonProcess t` at any `t : ℝ≥0`. -/
@[fun_prop]
theorem measurable_stdPoissonProcess (t : ℝ≥0) : Measurable (stdPoissonProcess t) :=
  TauCeti.Probability.measurable_renewalCountNat measurable_stdPoissonInterarrival t

/-- At every time `t : ℝ≥0`, `stdPoissonProcess t` has law `poissonMeasure t` under `stdExpSpace`.
-/
theorem hasLaw_stdPoissonProcess (t : ℝ≥0) :
    HasLaw (stdPoissonProcess t) (poissonMeasure t) stdExpSpace := by
  have h := TauCeti.Probability.hasLaw_renewalCountNat_poissonMeasure
    (T := stdPoissonInterarrival) (r := 1)
    iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival t
  rwa [one_mul] at h

/-- For all `s ≤ t` in `ℝ≥0`, the increment `stdPoissonProcess t - stdPoissonProcess s` has law
`poissonMeasure (t - s)` under `stdExpSpace`. -/
theorem hasLaw_sub_stdPoissonProcess {s t : ℝ≥0} (hst : s ≤ t) :
    HasLaw (fun ω ↦ stdPoissonProcess t ω - stdPoissonProcess s ω) (poissonMeasure (t - s))
      stdExpSpace := by
  have heq : (fun ω ↦ stdPoissonProcess t ω - stdPoissonProcess s ω) =
      fun ω ↦ TauCeti.Probability.renewalCountNat stdPoissonInterarrival (s + (t - s)) ω -
        TauCeti.Probability.renewalCountNat stdPoissonInterarrival s ω := by
    ext ω; rw [stdPoissonProcess_def, stdPoissonProcess_def, add_tsub_cancel_of_le hst]
  rw [heq]
  have h := TauCeti.Probability.hasLaw_renewalCountNat_sub_poissonMeasure
    (T := stdPoissonInterarrival) (r := 1) measurable_stdPoissonInterarrival
    iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival s (t - s)
  rwa [one_mul] at h

private lemma iIndepFun_fin_succ {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℕ} {f : Fin (r + 1) → Ω → ℕ}
    (hpre : iIndepFun (fun i : Fin r ↦ f i.castSucc) P)
    (hlast : IndepFun (f (Fin.last r)) (fun ω (i : Fin r) ↦ f i.castSucc ω) P) :
    iIndepFun f P := by
  rw [iIndepFun_iff_measure_inter_preimage_eq_mul]; intro S s hs
  let S₀ : Finset (Fin r) := S.preimage Fin.castSucc (Fin.castSucc_injective (n := r)).injOn
  let E₁ : Set Ω := ⋂ j ∈ S₀, f j.castSucc ⁻¹' s j.castSucc
  have hE₁_prod : P E₁ = ∏ j ∈ S₀, P (f j.castSucc ⁻¹' s j.castSucc) :=
    (iIndepFun_iff_measure_inter_preimage_eq_mul.mp hpre) S₀
      (fun j hj ↦ hs _ (Finset.mem_preimage.mp hj))
  have hE₁_eq : E₁ = (fun ω (j : Fin r) ↦ f j.castSucc ω) ⁻¹'
      (⋂ j ∈ S₀, (fun g : Fin r → ℕ ↦ g j) ⁻¹' s j.castSucc) := by ext ω; simp [E₁]
  have hE₁_meas : MeasurableSet (⋂ j ∈ S₀, (fun g : Fin r → ℕ ↦ g j) ⁻¹' s j.castSucc) :=
    MeasurableSet.biInter S₀.countable_toSet fun j hj ↦
      (measurable_pi_apply j) (hs _ (Finset.mem_preimage.mp hj))
  by_cases hmem : Fin.last r ∈ S
  · have hsplit : (⋂ i ∈ S, f i ⁻¹' s i) = (f (Fin.last r) ⁻¹' s (Fin.last r)) ∩ E₁ := by
      ext ω
      simp only [E₁, S₀, Set.mem_inter_iff, Set.mem_iInter, Finset.mem_preimage, Set.mem_preimage]
      refine ⟨fun h ↦ ⟨h _ hmem, fun j hj ↦ h j.castSucc hj⟩, fun ⟨h1, h2⟩ i hi ↦ ?_⟩
      by_cases hil : i = Fin.last r
      · exact hil ▸ h1
      · obtain ⟨j, rfl⟩ := Fin.exists_castSucc_eq.mpr hil; exact h2 j hi
    have hinter : P ((f (Fin.last r) ⁻¹' s (Fin.last r)) ∩ E₁) =
        P (f (Fin.last r) ⁻¹' s (Fin.last r)) * P E₁ := by
      rw [hE₁_eq]
      exact (indepFun_iff_measure_inter_preimage_eq_mul.mp hlast) _ _ (hs _ hmem) hE₁_meas
    have hprod_eq : ∏ j ∈ S₀, P (f j.castSucc ⁻¹' s j.castSucc) =
        ∏ i ∈ S.erase (Fin.last r), P (f i ⁻¹' s i) :=
      Finset.prod_bij (fun j _ ↦ j.castSucc)
        (fun j hj ↦ Finset.mem_erase.mpr ⟨(Fin.castSucc_lt_last j).ne, Finset.mem_preimage.mp hj⟩)
        (fun _ _ _ _ h ↦ Fin.castSucc_injective _ h)
        (fun i hi ↦ by
          rcases Finset.mem_erase.mp hi with ⟨hne, hiS⟩
          obtain ⟨j, rfl⟩ := Fin.exists_castSucc_eq.mpr hne
          exact ⟨j, Finset.mem_preimage.mpr hiS, rfl⟩) (fun _ _ ↦ rfl)
    rw [hsplit, hinter, hE₁_prod, hprod_eq, Finset.mul_prod_erase S (fun i ↦ P (f i ⁻¹' s i)) hmem]
  · have hE₁_full : (⋂ i ∈ S, f i ⁻¹' s i) = E₁ := by
      ext ω; simp only [E₁, S₀, Set.mem_iInter, Finset.mem_preimage, Set.mem_preimage]
      refine ⟨fun h j hj ↦ h j.castSucc hj, fun h i hi ↦ ?_⟩
      obtain ⟨j, rfl⟩ := Fin.exists_castSucc_eq.mpr (fun heq ↦ hmem (heq ▸ hi)); exact h j hi
    have hprod_eq : ∏ j ∈ S₀, P (f j.castSucc ⁻¹' s j.castSucc) = ∏ i ∈ S, P (f i ⁻¹' s i) :=
      Finset.prod_bij (fun j _ ↦ j.castSucc) (fun _ hj ↦ Finset.mem_preimage.mp hj)
        (fun _ _ _ _ h ↦ Fin.castSucc_injective _ h)
        (fun i hi ↦ by
          obtain ⟨j, rfl⟩ := Fin.exists_castSucc_eq.mpr (fun heq ↦ hmem (heq ▸ hi))
          exact ⟨j, Finset.mem_preimage.mpr hi, rfl⟩) (fun _ _ ↦ rfl)
    rw [hE₁_full, hE₁_prod, hprod_eq]

/-- The canonical standard Poisson process has independent increments (`HasIndepIncrements`). -/
theorem hasIndepIncrements_stdPoissonProcess :
    HasIndepIncrements stdPoissonProcess stdExpSpace := by
  intro r t ht
  induction r with
  | zero =>
    rw [iIndepFun_iff_measure_inter_preimage_eq_mul]; intro S s _
    rw [Finset.eq_empty_of_isEmpty S]; simp
  | succ r ih =>
    have ht' : Monotone (fun j : Fin (r + 1) ↦ t j.castSucc) := fun _ _ h ↦ ht h
    have hind_pre := ih (t := fun j ↦ t j.castSucc) ht'
    let t₀ : ℝ≥0 := t (Fin.last r).castSucc; let s₀ : ℝ≥0 := t (Fin.last (r + 1)) - t₀
    have ht₀_le : t₀ ≤ t (Fin.last (r + 1)) := ht (Fin.le_last _)
    have hfut := TauCeti.Probability.indepFun_renewalCountNat_future_history_of_expMeasure
      (T := stdPoissonInterarrival) (r := 1) measurable_stdPoissonInterarrival
      iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival t₀
    let ψ (g : Set.Iic t₀ → ℕ) (i : Fin r) : ℕ :=
      g ⟨t i.castSucc.succ, ht (Fin.succ_le_castSucc_iff.mpr (Fin.castSucc_lt_last i))⟩ -
        g ⟨t i.castSucc.castSucc, ht (Fin.castSucc_le_castSucc_iff.mpr (Fin.le_last i.castSucc))⟩
    have hψ_meas : Measurable ψ := measurable_pi_iff.mpr fun i ↦
      (measurable_pi_apply (⟨t i.castSucc.succ,
          ht (Fin.succ_le_castSucc_iff.mpr (Fin.castSucc_lt_last i))⟩ : Set.Iic t₀)).sub
        (measurable_pi_apply (⟨t i.castSucc.castSucc,
          ht (Fin.castSucc_le_castSucc_iff.mpr (Fin.le_last i.castSucc))⟩ : Set.Iic t₀))
    have hlast : IndepFun
        (fun ω ↦ stdPoissonProcess (t (Fin.last r).succ) ω -
          stdPoissonProcess (t (Fin.last r).castSucc) ω)
        (fun ω (i : Fin r) ↦ stdPoissonProcess (t i.castSucc.succ) ω -
          stdPoissonProcess (t i.castSucc.castSucc) ω) stdExpSpace := by
      refine (hfut.comp (measurable_pi_apply s₀) hψ_meas).congr
        (Eventually.of_forall fun ω ↦ ?_) (Eventually.of_forall fun ω ↦ ?_)
      · simp [stdPoissonProcess_def, t₀, s₀, add_tsub_cancel_of_le ht₀_le]
      · simp [ψ, stdPoissonProcess_def]
    exact iIndepFun_fin_succ hind_pre hlast

/-- For any monotone finite partition `t : Fin (r + 1) → ℝ≥0`, the increments of
`stdPoissonProcess` are mutually independent under `stdExpSpace`. -/
theorem indepFun_stdPoissonProcess_increments {r : ℕ} {t : Fin (r + 1) → ℝ≥0} (ht : Monotone t) :
    iIndepFun (fun (i : Fin r) ω ↦ stdPoissonProcess (t i.succ) ω -
      stdPoissonProcess (t i.castSucc) ω) stdExpSpace :=
  hasIndepIncrements_stdPoissonProcess r t ht

/-- **Strong law of large numbers for `stdPoissonProcess`**: almost surely under `stdExpSpace`,
`stdPoissonProcess t ω / t → 1` as `t → ∞`. -/
theorem ae_tendsto_stdPoissonProcess_div :
    ∀ᵐ ω ∂stdExpSpace,
      Tendsto (fun t : ℝ≥0 ↦ (stdPoissonProcess t ω : ℝ) / (t : ℝ)) atTop (𝓝 1) := by
  have h := TauCeti.Probability.ae_tendsto_renewalCountNat_div_of_expMeasure
    (T := stdPoissonInterarrival) (r := 1)
    (fun _ _ hij ↦ iIndepFun_stdPoissonInterarrival.indepFun hij) hasLaw_stdPoissonInterarrival
  filter_upwards [h] with ω hω
  simpa only [NNReal.coe_one, stdPoissonProcess_def] using hω

private lemma exists_grid_abs_sub_ge_half_of_monotone {h : ℝ≥0 → ℝ} (hh : Monotone h)
    {T : ℝ≥0} {ε : ℝ} (hε : 0 < ε) {m : ℕ} (hm : 1 ≤ m) (hmesh : (T : ℝ) / (m : ℝ) < ε / 2)
    (hex : ∃ t ≤ T, ε ≤ |h t - (t : ℝ)|) :
    ∃ k : Fin (m + 1),
      let gk : ℝ≥0 := ⟨(k : ℝ) * (T : ℝ) / (m : ℝ), by positivity⟩
      ε / 2 ≤ |h gk - (gk : ℝ)| := by
  rcases hex with ⟨t, ht, hdiff⟩
  let g (k : ℕ) : ℝ≥0 := ⟨(k : ℝ) * (T : ℝ) / (m : ℝ), by positivity⟩
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  rcases eq_or_lt_of_le ht with rfl | ht_lt
  · refine ⟨Fin.last m, ?_⟩
    have hgm : g m = t := NNReal.coe_injective (by
      change (m : ℝ) * (t : ℝ) / (m : ℝ) = (t : ℝ)
      exact mul_div_cancel_left₀ _ hm_pos.ne')
    have hlast : (⟨((Fin.last m : Fin (m + 1)) : ℕ) * (t : ℝ) / (m : ℝ),
        by positivity⟩ : ℝ≥0) = g m := rfl
    rw [hlast, hgm]; exact (half_le_self hε.le).trans hdiff
  · have hT_pos : 0 < (T : ℝ) := t.coe_nonneg.trans_lt (NNReal.coe_lt_coe.mpr ht_lt)
    let q : ℕ := ⌊(m : ℝ) * (t : ℝ) / (T : ℝ)⌋₊
    have hq_lt : q < m := (Nat.floor_lt (by positivity)).mpr <| by
      rw [div_lt_iff₀ hT_pos]; exact mul_lt_mul_of_pos_left (NNReal.coe_lt_coe.mpr ht_lt) hm_pos
    have hq_le : g q ≤ t := by
      rw [← NNReal.coe_le_coe]; change (q : ℝ) * (T : ℝ) / (m : ℝ) ≤ (t : ℝ)
      rw [div_le_iff₀ hm_pos, mul_comm (t : ℝ) (m : ℝ)]
      exact (le_div_iff₀ hT_pos).mp (Nat.floor_le (by positivity))
    have ht_le : t ≤ g (q + 1) := by
      rw [← NNReal.coe_le_coe]; change (t : ℝ) ≤ ((q + 1 : ℕ) : ℝ) * (T : ℝ) / (m : ℝ)
      rw [le_div_iff₀ hm_pos, mul_comm (t : ℝ) (m : ℝ)]
      have hlt_fl : (m : ℝ) * (t : ℝ) / (T : ℝ) < ((q + 1 : ℕ) : ℝ) := by
        simpa using Nat.lt_floor_add_one ((m : ℝ) * (t : ℝ) / (T : ℝ))
      exact (div_lt_iff₀ hT_pos).mp hlt_fl |>.le
    have hgap : (g (q + 1) : ℝ) - (g q : ℝ) = (T : ℝ) / (m : ℝ) := by
      change ((q + 1 : ℕ) : ℝ) * (T : ℝ) / (m : ℝ) - (q : ℝ) * (T : ℝ) / (m : ℝ) = _
      push_cast; ring
    rcases le_or_gt 0 (h t - (t : ℝ)) with hpos | hneg
    · rw [abs_of_nonneg hpos] at hdiff; refine ⟨⟨q + 1, Nat.succ_lt_succ hq_lt⟩, ?_⟩
      exact (by linarith [hh ht_le, NNReal.coe_le_coe.mpr hq_le] :
        ε / 2 ≤ h (g (q + 1)) - (g (q + 1) : ℝ)).trans (le_abs_self _)
    · rw [abs_of_neg hneg] at hdiff; refine ⟨⟨q, hq_lt.trans (Nat.lt_succ_self m)⟩, ?_⟩
      exact (by linarith [hh hq_le, NNReal.coe_le_coe.mpr ht_le] :
        ε / 2 ≤ (g q : ℝ) - h (g q)).trans (by rw [← abs_neg, neg_sub]; exact le_abs_self _)

/-- **Compact-horizon uniform law of large numbers in probability for `stdPoissonProcess`**:
for any scale sequence `a n → ∞`, `sup_{t ≤ T} |stdPoissonProcess (a n * t) / a n - t| → 0` in
probability for every `T : ℝ≥0`. -/
theorem tendstoInMeasure_sup_abs_stdPoissonProcess_div
    {a : ℕ → ℝ} (ha : Tendsto a atTop atTop) (T : ℝ≥0) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ stdExpSpace
      {ω | ∃ t ≤ T, ε ≤ |(stdPoissonProcess (Real.toNNReal (a n * (t : ℝ))) ω : ℝ) / a n -
        (t : ℝ)|}) atTop (𝓝 0) := by
  obtain ⟨m₀, hm₀⟩ := exists_nat_gt (2 * (T : ℝ) / ε)
  let m : ℕ := max m₀ 1; have hm1 : 1 ≤ m := le_max_right m₀ 1
  have hmesh : (T : ℝ) / (m : ℝ) < ε / 2 := by
    have hm_gt : 2 * (T : ℝ) / ε < (m : ℝ) := hm₀.trans_le (Nat.cast_le.mpr (le_max_left m₀ 1))
    rw [div_lt_iff₀ (by positivity : (0 : ℝ) < m)]; linarith [(div_lt_iff₀ hε).mp hm_gt]
  let g (k : Fin (m + 1)) : ℝ≥0 := ⟨(k : ℝ) * (T : ℝ) / (m : ℝ), by positivity⟩
  have hgrid (k : Fin (m + 1)) : Tendsto (fun n ↦ stdExpSpace
      {ω | ε / 2 ≤ |(stdPoissonProcess (Real.toNNReal (a n * (g k : ℝ))) ω : ℝ) / a n -
        (g k : ℝ)|}) atTop (𝓝 0) := by
    have hae : ∀ᵐ ω ∂stdExpSpace, Tendsto (fun n ↦
        (stdPoissonProcess (Real.toNNReal (a n * (g k : ℝ))) ω : ℝ) / a n) atTop (𝓝 (g k : ℝ)) := by
      filter_upwards [ae_tendsto_stdPoissonProcess_div] with ω hω
      rcases eq_or_lt_of_le (g k).coe_nonneg with hk0 | hk_pos
      · refine tendsto_const_nhds.congr fun n ↦ by simp [← hk0]
      · have hcomp := (hω.comp (tendsto_real_toNNReal_atTop.comp
          (ha.atTop_mul_const hk_pos))).mul_const (g k : ℝ)
        rw [one_mul] at hcomp; refine hcomp.congr' ?_
        filter_upwards [ha.eventually_gt_atTop 0] with n han
        dsimp only [Function.comp_apply]
        rw [Real.coe_toNNReal _ (mul_nonneg han.le hk_pos.le)]; field_simp [han.ne', hk_pos.ne']
    have him := tendstoInMeasure_of_tendsto_ae (fun n ↦ ((measurable_from_top.comp
      (measurable_stdPoissonProcess _)).div_const _).aestronglyMeasurable) hae
    rw [tendstoInMeasure_iff_norm] at him
    simpa only [Real.norm_eq_abs, Function.comp_apply] using him (ε / 2) (half_pos hε)
  have hsum_tend : Tendsto (fun n ↦ ∑ k : Fin (m + 1), stdExpSpace
      {ω | ε / 2 ≤ |(stdPoissonProcess (Real.toNNReal (a n * (g k : ℝ))) ω : ℝ) / a n -
        (g k : ℝ)|}) atTop (𝓝 0) := by
    have hgen (S : Finset (Fin (m + 1))) : Tendsto (fun n ↦ ∑ k ∈ S, stdExpSpace
        {ω | ε / 2 ≤ |(stdPoissonProcess (Real.toNNReal (a n * (g k : ℝ))) ω : ℝ) / a n -
          (g k : ℝ)|}) atTop (𝓝 0) :=
      Finset.induction (by simp) (fun k S hk ih ↦ by
        simpa [Finset.sum_insert hk] using (hgrid k).add ih) S
    exact hgen Finset.univ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum_tend
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [ha.eventually_gt_atTop 0] with n han
  have hsub : {ω | ∃ t ≤ T, ε ≤ |(stdPoissonProcess (Real.toNNReal (a n * (t : ℝ))) ω : ℝ) / a n -
      (t : ℝ)|} ⊆ ⋃ k : Fin (m + 1),
      {ω | ε / 2 ≤ |(stdPoissonProcess (Real.toNNReal (a n * (g k : ℝ))) ω : ℝ) / a n -
        (g k : ℝ)|} := fun ω hω ↦ by
    let h (t : ℝ≥0) : ℝ := (stdPoissonProcess (Real.toNNReal (a n * (t : ℝ))) ω : ℝ) / a n
    have hh : Monotone h := fun s t hst ↦ div_le_div_of_nonneg_right (Nat.cast_le.mpr
      (monotone_stdPoissonProcess ω (Real.toNNReal_mono
        (mul_le_mul_of_nonneg_left (NNReal.coe_le_coe.mpr hst) han.le)))) han.le
    rcases exists_grid_abs_sub_ge_half_of_monotone hh hε hm1 hmesh hω with ⟨k, hk⟩
    exact Set.mem_iUnion.mpr ⟨k, hk⟩
  exact (measure_mono hsub).trans ((measure_iUnion_le _).trans (tsum_fintype _).le)

private lemma monotone_toNNReal_mul (a : ℝ) :
    Monotone (fun t : ℝ≥0 ↦ Real.toNNReal (a * (t : ℝ))) := fun s t hst ↦ by
  by_cases ha : 0 ≤ a
  · exact Real.toNNReal_mono (mul_le_mul_of_nonneg_left (NNReal.coe_le_coe.mpr hst) ha)
  · push Not at ha
    simp [Real.toNNReal_of_nonpos (mul_nonpos_of_nonpos_of_nonneg ha.le s.coe_nonneg),
      Real.toNNReal_of_nonpos (mul_nonpos_of_nonpos_of_nonneg ha.le t.coe_nonneg)]

private lemma isRightContinuous_stdPoisson_comp_mul (a : ℝ) (ω : ℕ → ℝ) :
    IsRightContinuous (fun t : ℝ≥0 ↦ stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω) := by
  intro t
  by_cases ha : 0 < a
  · have hmono : StrictMono (fun s : ℝ≥0 ↦ Real.toNNReal (a * (s : ℝ))) := fun s₁ s₂ hs ↦ by
      have hlt : a * (s₁ : ℝ) < a * (s₂ : ℝ) := mul_lt_mul_of_pos_left (NNReal.coe_lt_coe.mpr hs) ha
      exact (Real.toNNReal_lt_toNNReal_iff ((mul_nonneg ha.le s₁.coe_nonneg).trans_lt hlt)).mpr hlt
    have hcont : Continuous (fun s : ℝ≥0 ↦ Real.toNNReal (a * (s : ℝ))) :=
      continuous_real_toNNReal.comp (continuous_const.mul NNReal.continuous_coe)
    exact (isRightContinuous_stdPoissonProcess ω _).comp hcont.continuousAt.continuousWithinAt
      fun _ hs ↦ hmono hs
  · push Not at ha
    rw [show (fun s : ℝ≥0 ↦ stdPoissonProcess (Real.toNNReal (a * (s : ℝ))) ω) = fun _ ↦ 0 from
      funext fun s ↦ by
        rw [Real.toNNReal_of_nonpos (mul_nonpos_of_nonpos_of_nonneg ha s.coe_nonneg),
          stdPoissonProcess_zero]]
    exact continuous_const.continuousWithinAt

/-- Every diffusively rescaled unit-rate Poisson trajectory is càdlàg on `ℝ≥0`. -/
lemma isCadlag_stdPoissonScaledCadlag (a : ℝ) (ω : ℕ → ℝ) :
    IsCadlag (fun t : ℝ≥0 ↦
      ((stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ) - a * (t : ℝ)) / √a) := by
  have h1 : IsCadlag (fun t : ℝ≥0 ↦ (stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ)) :=
    (isCadlag_nat_of_monotone_isRightContinuous
      (fun _ _ hst ↦ monotone_stdPoissonProcess ω (monotone_toNNReal_mul a hst))
      (isRightContinuous_stdPoisson_comp_mul a ω)).continuous_comp continuous_of_discreteTopology
  have h2 : IsCadlag (fun t : ℝ≥0 ↦ a * (t : ℝ)) :=
    (continuous_const.mul NNReal.continuous_coe).isCadlag
  convert (h1.sub h2).const_smul (√a)⁻¹ using 1
  ext t; simp [div_eq_inv_mul]

/-- Diffusively scaled unit-rate Poisson càdlàg path in `SkorokhodSpace ℝ`. -/
def stdPoissonScaledCadlag (a : ℝ) (ω : ℕ → ℝ) : SkorokhodSpace ℝ :=
  ⟨fun t ↦ ((stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ) - a * (t : ℝ)) / √a,
    isCadlag_stdPoissonScaledCadlag a ω⟩

theorem stdPoissonScaledCadlag_def (a : ℝ) (ω : ℕ → ℝ) :
    stdPoissonScaledCadlag a ω =
      ⟨fun t ↦ ((stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ) - a * (t : ℝ)) / √a,
        isCadlag_stdPoissonScaledCadlag a ω⟩ := by rfl

@[simp, grind =]
theorem stdPoissonScaledCadlag_apply (a : ℝ) (ω : ℕ → ℝ) (t : ℝ≥0) :
    stdPoissonScaledCadlag a ω t =
      ((stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ) - a * (t : ℝ)) / √a := by rfl

/-- Pointwise evaluation formula for `stdPoissonScaledCadlag a`, holding `stdExpSpace`-almost
everywhere for all times `t : ℝ≥0`. -/
theorem ae_stdPoissonScaledCadlag_apply (a : ℝ) :
    ∀ᵐ ω ∂stdExpSpace, ∀ t : ℝ≥0, stdPoissonScaledCadlag a ω t =
      ((stdPoissonProcess (Real.toNNReal (a * (t : ℝ))) ω : ℝ) - a * (t : ℝ)) / √a :=
  Eventually.of_forall fun _ _ ↦ rfl

/-- Measurability of the diffusively rescaled Poisson càdlàg path `stdPoissonScaledCadlag a`. -/
@[fun_prop]
theorem measurable_stdPoissonScaledCadlag (a : ℝ) : Measurable (stdPoissonScaledCadlag a) :=
  SkorokhodSpace.measurable_iff_eval.mpr fun _ ↦
    (((measurable_from_top.comp (measurable_stdPoissonProcess _)).sub measurable_const).div_const _)

/-- **Functional Central Limit Theorem for the standard unit-rate Poisson process**: for every
scale sequence `a n → ∞`, `stdPoissonScaledCadlag (a n)` converges in distribution in
`SkorokhodSpace ℝ` to `SkorokhodSpace.ofContinuous ∘ gluedWienerPath`. -/
theorem tendstoInDistribution_stdPoissonScaledCadlag {a : ℕ → ℝ} (ha : Tendsto a atTop atTop) :
    TendstoInDistribution (fun n ↦ stdPoissonScaledCadlag (a n)) atTop
      (SkorokhodSpace.ofContinuous ∘ gluedWienerPath)
      (fun _ ↦ stdExpSpace) stdWienerInfinitePi := by
  obtain ⟨N₀, hN₀⟩ := eventually_atTop.mp (ha.eventually_ge_atTop (1 : ℝ))
  let a' : ℕ → ℝ := fun n ↦ a (n + N₀)
  have ha'1 : ∀ n, 1 ≤ a' n := fun n ↦ hN₀ (n + N₀) (Nat.le_add_left N₀ n)
  have ha'0 : ∀ n, 0 ≤ a' n := fun n ↦ zero_le_one.trans (ha'1 n)
  have ha' : Tendsto a' atTop atTop := ha.comp (tendsto_add_atTop_nat N₀)
  let Y : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ 1 - (stdPoissonInterarrival j ω : ℝ)
  have hY_indep : iIndepFun Y stdExpSpace := iIndepFun_stdPoissonInterarrival.comp
    (fun _ (x : ℝ≥0) ↦ 1 - (x : ℝ)) (fun _ ↦ measurable_const.sub measurable_coe_nnreal_real)
  have hY_ident (j : ℕ) : IdentDistrib (Y j) (Y 0) stdExpSpace stdExpSpace :=
    ((hasLaw_stdPoissonInterarrival j).identDistrib (hasLaw_stdPoissonInterarrival 0)).comp
      (measurable_const_sub _)
  have hT0_mp : MeasurePreserving (fun ω ↦ (stdPoissonInterarrival 0 ω : ℝ)) stdExpSpace
      (expMeasure 1) :=
    ⟨(measurable_stdPoissonInterarrival 0).coe_nnreal_real,
      (hasLaw_stdPoissonInterarrival 0).map_eq⟩
  have hT0_L2 : MemLp (fun ω ↦ (stdPoissonInterarrival 0 ω : ℝ)) 2 stdExpSpace :=
    (TauCeti.Probability.memLp_id_expMeasure one_pos).comp_measurePreserving hT0_mp
  have hY_L2 : MemLp (Y 0) 2 stdExpSpace := (memLp_const 1).sub hT0_L2
  have hY_mean : stdExpSpace[Y 0] = 0 := by
    dsimp only [Y]
    rw [integral_sub (integrable_const 1) (hT0_L2.integrable one_le_two), integral_const,
      probReal_univ, smul_eq_mul, one_mul, (hasLaw_stdPoissonInterarrival 0).integral_eq,
      TauCeti.Probability.integral_id_expMeasure one_pos, inv_one, sub_self]
  have hY_var : Var[Y 0; stdExpSpace] = (1 : ℝ) ^ 2 := by
    have hfun : Y 0 = fun ω ↦ (1 : ℝ) + (-(fun ω' ↦ (stdPoissonInterarrival 0 ω' : ℝ))) ω :=
      funext fun _ ↦ by dsimp [Y]; ring
    rw [hfun, variance_const_add hT0_L2.aestronglyMeasurable.neg, variance_neg,
      (hasLaw_stdPoissonInterarrival 0).variance_eq,
      TauCeti.Probability.variance_id_expMeasure one_pos]
    norm_num
  let Un (n : ℕ) (ω : ℕ → ℝ) : SkorokhodSpace ℝ :=
    cadlagFloorSumPath (a' n) (1 * √(a' n))⁻¹ 0 (ha'0 n) (fun j ↦ Y j ω)
  have hU_dist : TendstoInDistribution Un atTop
      (SkorokhodSpace.ofContinuous ∘ gluedWienerPath)
      (fun _ ↦ stdExpSpace) stdWienerInfinitePi := by
    have hdonsk := tendstoInDistribution_cadlagFloorSumPath_of_iid hY_indep hY_ident hY_L2
      one_pos hY_var ha'0 ha'
    simpa only [Un, hY_mean] using hdonsk
  let τn (n : ℕ) (ω : ℕ → ℝ) (t : ℝ≥0) : ℝ≥0 :=
    (stdPoissonProcess (Real.toNNReal (a' n * (t : ℝ))) ω : ℝ≥0) / Real.toNNReal (a' n)
  have hτ_mono (n : ℕ) (ω : ℕ → ℝ) : Monotone (τn n ω) := fun _ _ hst ↦
    div_le_div_of_nonneg_right (Nat.cast_le.mpr
      (monotone_stdPoissonProcess ω (monotone_toNNReal_mul (a' n) hst))) zero_le
  have hτ_rc (n : ℕ) (ω : ℕ → ℝ) : IsRightContinuous (τn n ω) := fun t ↦
    ((continuous_of_discreteTopology.continuousAt.comp_continuousWithinAt
      (isRightContinuous_stdPoisson_comp_mul (a' n) ω t)).div_const _)
  have hτ_lim : ∀ (T : ℝ≥0) (r : ℝ), 0 < r →
      Tendsto (fun n ↦ stdExpSpace {ω | ∃ t ≤ T, r ≤ |(τn n ω t : ℝ) - (t : ℝ)|})
        atTop (𝓝 0) := fun T r hr ↦
    (tendstoInMeasure_sup_abs_stdPoissonProcess_div ha' T hr).congr fun n ↦ by
      congr 1; ext ω; simp only [Set.mem_ofPred_eq, τn, NNReal.coe_div, NNReal.coe_natCast,
        Real.coe_toNNReal _ (ha'0 n)]
  let Vn (n : ℕ) (ω : ℕ → ℝ) : SkorokhodSpace ℝ :=
    (Un n ω).compTimeChange (τn n ω) (hτ_mono n ω) (hτ_rc n ω)
  have hV_approx : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ stdExpSpace
        {ω | ∃ t ≤ T, ε ≤ dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t)})
        atTop (𝓝 0) := by
    intro T ε hε
    let M : ℕ := ⌈(T : ℝ) + 1⌉₊ + 1; let Nidx (n : ℕ) : ℕ := ⌊(M : ℝ) * a' n⌋₊ + 1
    have hM_pos : (0 : ℝ) < M := Nat.cast_pos.mpr (Nat.succ_pos _)
    have hT_lt_M : (T : ℝ) + 1 ≤ (M : ℝ) := (Nat.le_ceil _).trans (by exact_mod_cast Nat.le_succ _)
    have hmax := ((tendstoInMeasure_maxNormDivSqrt (fun k ↦
      (hasLaw_stdPoissonInterarrival k).identDistrib (hasLaw_stdPoissonInterarrival 0))
      hT0_L2).comp (tendsto_atTop_mono (fun n ↦ Nat.le_succ _)
        (tendsto_nat_floor_atTop.comp (ha'.const_mul_atTop hM_pos))))
    rw [tendstoInMeasure_iff_norm] at hmax
    let c : ℝ := ε / √((M : ℝ) + 1)
    have hc : 0 < c := div_pos hε (Real.sqrt_pos.mpr (by positivity))
    have hnonexp_null :
        stdExpSpace {ω | ¬ Tendsto (fun k ↦ TauCeti.Probability.arrival stdPoissonInterarrival k ω)
          atTop atTop} = 0 := ae_iff.mp
      (TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r := 1)
        iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival)
    have hbound (n : ℕ) :
        stdExpSpace {ω | ∃ t ≤ T, ε ≤ dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t)} ≤
          stdExpSpace {ω | ∃ t ≤ T, (1 : ℝ) ≤ |(τn n ω t : ℝ) - (t : ℝ)|} +
            stdExpSpace {ω | c ≤ ‖maxNormDivSqrt
              (fun k ω ↦ (stdPoissonInterarrival k ω : ℝ)) (Nidx n) ω - 0‖} := by
      have ha_pos : 0 < a' n := zero_lt_one.trans_le (ha'1 n)
      have ha_rt : 0 < √(a' n) := Real.sqrt_pos.mpr ha_pos
      have hsub : {ω | ∃ t ≤ T, ε ≤ dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t)} ⊆
          ({ω | ∃ t ≤ T, (1 : ℝ) ≤ |(τn n ω t : ℝ) - (t : ℝ)|} ∪
            {ω | c ≤ ‖maxNormDivSqrt
              (fun k ω ↦ (stdPoissonInterarrival k ω : ℝ)) (Nidx n) ω - 0‖}) ∪
          {ω | ¬ Tendsto (fun k ↦ TauCeti.Probability.arrival stdPoissonInterarrival k ω)
            atTop atTop} := by
        rintro ω ⟨t, ht, hdiff⟩
        by_cases hnon : Tendsto (fun k ↦ TauCeti.Probability.arrival stdPoissonInterarrival k ω)
            atTop atTop
        · by_cases hτbad : ∃ s ≤ T, (1 : ℝ) ≤ |(τn n ω s : ℝ) - (s : ℝ)|
          · exact Or.inl (Or.inl hτbad)
          · push Not at hτbad; refine Or.inl (Or.inr ?_)
            let k : ℕ := stdPoissonProcess (Real.toNNReal (a' n * (t : ℝ))) ω
            have hk_lt_N : k < Nidx n := by
              have hk_div : (k : ℝ) / a' n < (T : ℝ) + 1 := by
                have hk_coe : (k : ℝ) / a' n = (τn n ω t : ℝ) := by
                  simp [k, τn, Real.coe_toNNReal _ ha_pos.le]
                linarith [(abs_lt.mp (hτbad t ht)).2,
                  show (t : ℝ) ≤ (T : ℝ) from NNReal.coe_le_coe.mpr ht]
              exact Nat.lt_succ_of_le (Nat.le_floor ((div_lt_iff₀ ha_pos).mp
                (hk_div.trans_le hT_lt_M)).le)
            have hfl_τ : ⌊a' n * (τn n ω t : ℝ)⌋₊ = k := by
              have hτ_coe : (τn n ω t : ℝ) = (k : ℝ) / a' n := by
                simp [k, τn, Real.coe_toNNReal _ ha_pos.le]
              rw [hτ_coe, mul_div_cancel₀ _ ha_pos.ne', Nat.floor_natCast]
            have hsub_eq : stdPoissonScaledCadlag (a' n) ω t - Vn n ω t =
                (√(a' n))⁻¹ * ((TauCeti.Probability.arrival stdPoissonInterarrival k ω : ℝ) -
                  a' n * (t : ℝ)) := by
              simp only [stdPoissonScaledCadlag_apply, Vn, SkorokhodSpace.compTimeChange_apply, Un,
                cadlagFloorSumPath_apply, one_mul, hfl_τ, Y, sub_zero, Finset.sum_sub_distrib,
                Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one,
                TauCeti.Probability.arrival_def, NNReal.coe_sum, div_eq_inv_mul]
              ring
            have heq_iff := (TauCeti.Probability.renewalCountNat_eq_iff hnon).mp
              (rfl : TauCeti.Probability.renewalCountNat stdPoissonInterarrival
                (Real.toNNReal (a' n * (t : ℝ))) ω = k)
            have harr_le : (TauCeti.Probability.arrival stdPoissonInterarrival k ω : ℝ) ≤
                a' n * (t : ℝ) := by
              have := NNReal.coe_le_coe.mpr heq_iff.1
              rwa [Real.coe_toNNReal _ (mul_nonneg ha_pos.le t.coe_nonneg)] at this
            have harr_gt : a' n * (t : ℝ) <
                (TauCeti.Probability.arrival stdPoissonInterarrival k ω : ℝ) +
                  (stdPoissonInterarrival k ω : ℝ) := by
              have := NNReal.coe_lt_coe.mpr heq_iff.2
              rwa [Real.coe_toNNReal _ (mul_nonneg ha_pos.le t.coe_nonneg),
                TauCeti.Probability.arrival_succ, NNReal.coe_add] at this
            have hdiff_le : dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t) ≤
                (stdPoissonInterarrival k ω : ℝ) / √(a' n) := by
              rw [Real.dist_eq, hsub_eq, abs_mul, abs_of_pos (inv_pos.mpr ha_rt),
                abs_of_nonpos (sub_nonpos.mpr harr_le), neg_sub, inv_mul_eq_div]
              exact div_le_div_of_nonneg_right (by linarith) ha_rt.le
            have hTk_ge : ε * √(a' n) ≤ ‖(stdPoissonInterarrival k ω : ℝ)‖ := by
              simpa [Real.norm_eq_abs, abs_of_nonneg (stdPoissonInterarrival k ω).coe_nonneg] using
                (le_div_iff₀ ha_rt).mp (hdiff.trans hdiff_le)
            have hN_le : (Nidx n : ℝ) ≤ ((M : ℝ) + 1) * a' n := by
              have hfl := Nat.floor_le (mul_nonneg hM_pos.le ha_pos.le)
              dsimp only [Nidx]; push_cast; nlinarith [ha'1 n]
            have hc_mul : c * √(Nidx n : ℝ) ≤ ε * √(a' n) := by
              have hrt_le : √(Nidx n : ℝ) ≤ √((M : ℝ) + 1) * √(a' n) := by
                rw [← Real.sqrt_mul (by positivity)]; exact Real.sqrt_le_sqrt hN_le
              calc c * √(Nidx n : ℝ)
                _ ≤ (ε / √((M : ℝ) + 1)) * (√((M : ℝ) + 1) * √(a' n)) :=
                  mul_le_mul_of_nonneg_left hrt_le hc.le
                _ = ε * √(a' n) := by
                  field_simp [(Real.sqrt_pos.mpr (by positivity : (0 : ℝ) < (M : ℝ) + 1)).ne']
            have hmax_ge : c ≤ maxNormDivSqrt
                (fun j ω ↦ (stdPoissonInterarrival j ω : ℝ)) (Nidx n) ω :=
              (le_maxNormDivSqrt_iff _ _ _ hc).mpr ⟨k, hk_lt_N, hc_mul.trans hTk_ge⟩
            simpa only [Set.mem_ofPred_eq, Pi.zero_apply, sub_zero, Real.norm_eq_abs,
              abs_of_nonneg (maxNormDivSqrt_nonneg _ (Nidx n) ω)] using hmax_ge
        · exact Or.inr hnon
      exact (measure_mono hsub).trans ((measure_union_le _ _).trans <| by
        rw [hnonexp_null, add_zero]; exact measure_union_le _ _)
    have hsum := (hτ_lim T 1 zero_lt_one).add (hmax c hc); rw [add_zero] at hsum
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum (fun _ ↦ bot_le) hbound
  have happrox_U : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ stdExpSpace
        {ω | ∃ t ≤ T, ε ≤ dist (stdPoissonScaledCadlag (a' n) ω t) (Un n ω t)})
        atTop (𝓝 0) := by
    intro T ε hε
    have hsum := (hV_approx T (ε / 2) (half_pos hε)).add
      (SkorokhodSpace.tendstoInMeasure_sup_abs_compTimeChange_sub hU_dist hτ_lim T (half_pos hε))
    rw [add_zero] at hsum
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum
      (fun _ ↦ bot_le) fun n ↦ ?_
    refine (measure_mono ?_).trans (measure_union_le _ _)
    rintro ω ⟨t, ht, hdist⟩
    by_cases h1 : ε / 2 ≤ dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t)
    · exact Or.inl ⟨t, ht, h1⟩
    · refine Or.inr ⟨t, ht, ?_⟩
      have htri := dist_triangle (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t) (Un n ω t)
      have h1' : dist (stdPoissonScaledCadlag (a' n) ω t) (Vn n ω t) < ε / 2 := not_le.mp h1
      have hVn_eq : Vn n ω t = (Un n ω) (τn n ω t) := SkorokhodSpace.compTimeChange_apply _ _ _ _ _
      change ε / 2 ≤ |(Un n ω) (τn n ω t) - (Un n ω) t|
      rw [← hVn_eq, ← Real.dist_eq]; linarith
  have hshift := SkorokhodSpace.tendstoInDistribution_of_uniform_approx_on_Iic
    (fun n ↦ (measurable_stdPoissonScaledCadlag (a' n)).aemeasurable) hU_dist happrox_U
  exact ⟨fun n ↦ (measurable_stdPoissonScaledCadlag (a n)).aemeasurable,
    hshift.aemeasurable_limit, (tendsto_add_atTop_iff_nat N₀).mp hshift.tendsto⟩

/-- **Active non-vacuity witness** for the canonical unit-rate Poisson process: zero initial count,
Poisson marginals, independent increments, almost-sure SLLN, compact-uniform LLN in probability,
and functional CLT along `a n = n + 1`. -/
theorem exists_stdPoisson_fclt_and_lln_witness :
    (∀ ω, stdPoissonProcess 0 ω = 0) ∧
    (∀ t : ℝ≥0, HasLaw (stdPoissonProcess t) (poissonMeasure t) stdExpSpace) ∧
    HasIndepIncrements stdPoissonProcess stdExpSpace ∧
    (∀ᵐ ω ∂stdExpSpace,
      Tendsto (fun t : ℝ≥0 ↦ (stdPoissonProcess t ω : ℝ) / (t : ℝ)) atTop (𝓝 1)) ∧
    (∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
      Tendsto (fun n : ℕ ↦ stdExpSpace
        {ω | ∃ t ≤ T, ε ≤ |(stdPoissonProcess (Real.toNNReal (((n : ℝ) + 1) * (t : ℝ))) ω : ℝ) /
          ((n : ℝ) + 1) - (t : ℝ)|}) atTop (𝓝 0)) ∧
    TendstoInDistribution (fun (n : ℕ) ↦ stdPoissonScaledCadlag ((n : ℝ) + 1)) atTop
      (SkorokhodSpace.ofContinuous ∘ gluedWienerPath)
      (fun _ ↦ stdExpSpace) stdWienerInfinitePi := by
  have ha : Tendsto (fun n : ℕ ↦ (n : ℝ) + 1) atTop atTop :=
    tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds
  exact ⟨stdPoissonProcess_zero, hasLaw_stdPoissonProcess, hasIndepIncrements_stdPoissonProcess,
    ae_tendsto_stdPoissonProcess_div,
    fun T _ hε ↦ tendstoInMeasure_sup_abs_stdPoissonProcess_div ha T hε,
    tendstoInDistribution_stdPoissonScaledCadlag ha⟩

end PoissonProcessAndFCLT

end ProbabilityTheory
