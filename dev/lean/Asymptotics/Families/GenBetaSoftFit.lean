module

public import Asymptotics.Families.GenBetaSoftWidths
public import Asymptotics.Families.GenBetaSoftRecovery
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Exact optimization and a profiled approximate maximizer

The sharp branch uses the best feasible shift at each rate. Positive
width denotes an ordinary generalized beta fit. On any bounded window
a winner of either type nearly maximizes the left gamma profile.

## Deviations

The observations are positive log distances c + x. The comparison
covers all positive parameters and all sharp rates. Gamma competitors
are excluded separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

def Beats (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) (z : ℝ) : Prop :=
  (∀ A > 0, profiled hn r x (A, 0) ≤ z) ∧
  ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q → sample (fun i ↦ c + x i) a p q ≤ z

/-- A report consists of rate and width, plus the upper shape on the finite branch. -/
def Wins (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) (v : ℝ × ℝ) (q : ℝ) : Prop :=
  (0 < v.1 ∧ v.2 = 0 ∧ Beats hn r c x (profiled hn r x v)) ∨
  ∃ a p : ℝ, 0 < a ∧ 0 < p ∧ 0 < q ∧ v = (p * a, n * r / a) ∧
    Beats hn r c x (sample (fun i ↦ c + x i) a p q)

theorem Wins.domain (hr : 0 < r) {hn : 0 < n} (hw : Wins hn r c x v q) :
    v ∈ profileDomain := by
  rcases hw with ⟨hp, hz, _⟩ | ⟨a, p, ha, hp, _, rfl, _⟩
  · exact ⟨hp, hz.ge⟩
  · exact ⟨mul_pos hp ha, div_nonneg (by positivity) ha.le⟩

theorem sharp_truth (hn : 0 < n) (hr : 0 < r) (hx : ∀ j, 0 ≤ x j) :
    (∑ j, (log r - r * x j)) ≤ profiled hn r x (r, 0) := by
  rw [profile_sharp hn hr]
  have hc : contact hn r x ≤ 0 := by
    obtain ⟨j, hj⟩ := Twopiece4GedProfilePath.first_witness hn (rawMarks r x)
    unfold contact
    rw [hj]
    exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr
      (mul_nonneg (by positivity) (hx j))) (by positivity)
  exact Finset.sum_le_sum fun j _ ↦ by nlinarith

theorem window_comparison (hr : 0 < r) (hc : 0 < c) {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ (hn : 0 < n) (x : Fin n → ℝ), (∀ j, 0 ≤ x j) →
      ∀ v q, Wins hn r c x v q → v.1 ≤ R → v.2 ≤ R →
      ∀ A ∈ Ioc (0 : ℝ) R, ∀ t ∈ Icc (0 : ℝ) R,
        profiled hn r x (A, t) ≤ profiled hn r x v + ε := by
  let δ := ε / (2 * R)
  have hd : 0 < δ := by unfold δ; positivity
  have hd' : δ * R = ε / 2 := by unfold δ; field_simp
  filter_upwards [bounded_window hr hc hR hd] with n hn'
  intro hn x hx v q hw hA ht A hA' t ht'
  have lower {z : ℝ} (hz : Beats hn r c x z) : profiled hn r x (A, t) ≤ z + ε / 2 := by
    rcases ht'.1.eq_or_lt with h | h
    · rw [← h]
      exact (hz.1 A hA'.1).trans (by linarith)
    have h₁ := (hn' hn x hx A hA' t ⟨h, ht'.2⟩).1
    have ha : 0 < n * r / t := by positivity
    have hp := div_pos hA'.1 ha
    have h₂ := hz.2 _ _ _ ha hp (trial_pos hn (fun i ↦ c + x i) (n * r / t) hp)
    linarith [mul_le_mul_of_nonneg_left ht'.2 hd.le]
  rcases hw with ⟨_, _, hb⟩ | ⟨a, p, ha, hp, hq, rfl, hb⟩
  · exact (lower hb).trans (by linarith)
  have h₁ := (hn' hn x hx (p * a) ⟨mul_pos hp ha, hA⟩ (n * r / a)
    ⟨by positivity, ht⟩).2 q hq
  have hn₀ : (n : ℝ) ≠ 0 := by positivity
  rw [show n * r / (n * r / a) = a by field_simp, mul_div_cancel_right₀ p ha.ne'] at h₁
  change n * r / a ≤ R at ht
  change profiled hn r x (A, t) ≤ profiled hn r x (p * a, n * r / a) + ε
  linarith [lower hb, mul_le_mul_of_nonneg_left ht hd.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

def Global (s : IIDSample P (expMeasure r)) (c : ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ) : Prop :=
  ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
    Wins hn r c (fun j ↦ s.obs j i.2) (m.estimate i.1 i.2) (Q.estimate i.1 i.2)

omit [IsProbabilityMeasure P] in
theorem positive_data (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ j : Fin i.1, 0 ≤ s.obs j i.2 := by
  have he : ∀ᵐ ω ∂P, ∀ j, 0 < s.obs j ω :=
    ae_all_iff.mpr fun j ↦ TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (s.law j)
  apply highProbability_iff.mpr
  exact tendsto_const_nhds.congr fun n ↦ (ae_iff.mp (he.mono fun ω hw (j : Fin n) ↦ (hw j).le)).symm

theorem hard_eq {n : ℕ} (hn : 0 < n) {a : ℝ} (ha : 0 < a) (d : Fin n → ℝ)
    {A : ℝ} (hA : 0 < A) (hfit : ∀ b > 0, profiled hn a d (b, 0) ≤ profiled hn a d (A, 0)) :
    A⁻¹=(∑ i,d i)/(n:ℝ)+contact hn a d := by
  let f (b : ℝ) := ∑ i, (log b+b*(-d i-contact hn a d))
  have hmax : IsMaxOn f (Ioi 0) A := by
    intro b hb
    have h := hfit b hb
    change profiled hn a d (b, 0)≤profiled hn a d (A, 0) at h
    change f b≤f A
    simpa only [profile_sharp hn ha,f] using h
  have hd (i : Fin n) : HasDerivAt (fun b ↦ log b+b*(-d i-contact hn a d))
      (A⁻¹+(-d i-contact hn a d)) A := by
    convert (hasDerivAt_log hA.ne').add
      ((hasDerivAt_id A).mul_const (-d i-contact hn a d)) using 1 <;> first | rfl | simp
  have H := (hmax.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Finset.sum_neg_distrib] at H
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  apply (mul_left_cancel₀ hnR)
  rw [mul_add,show (n:ℝ)*((∑ i,d i)/(n:ℝ))=∑ i,d i by field_simp [hnR]]
  linarith

theorem hard_sample {n : ℕ} (hn : 0 < n) (ha : 0 < a)
    (s : IIDSample P (expMeasure a)) (w : Ω) {A : ℝ} (hA : 0 < A)
    (hfit : ∀ b > 0, profiled hn a (fun i : Fin n ↦ s.obs i w) (b, 0) ≤
      profiled hn a (fun i : Fin n ↦ s.obs i w) (A, 0)) :
    A=Threshold.exponentialShape s n w := by
  have h := hard_eq hn ha _ hA hfit
  rw [contact_sample hn ha s w] at h
  unfold Threshold.exponentialShape Threshold.exponentialGapMean empiricalMean
  simp only [id_eq,smul_eq_mul]
  have he : (∑ i : Fin n,s.obs i w)/(n:ℝ) + -Threshold.sampleMin s n w =
      (n:ℝ)⁻¹ * ∑ i∈Finset.range n,s.obs i w - Threshold.sampleMin s n w := by
    rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ s.obs i w)]
    ring
  rw [he] at h
  rw [← h,inv_inv]

end
end Asymptotics.GenBetaSoft
end
