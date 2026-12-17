module

public import UnivariateML.Family.Discrete2
public import UnivariateML.Family.Zero6

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Positive truncation and zero modification with fixed parent parameters,
and the logarithmic-series hurdle with the attained atom at one.

Deviations: the fixed-parent results take the positive-part likelihood as an
input, with compatibility expressed by positivity. In the logarithmic case
the positive sample is explicit and the zero count is recorded separately. -/

@[expose] public section

open Set Real

namespace UnivariateML.Hurdle

open Truncation Zero6

/-- When the conditional law is completely specified, compatibility is the
only test. Its single admissible parameter is the unique positive fit. -/
theorem fixed_truncated {P : Type*} (L : P → ℝ) (p : P) :
    (∃! q, q ∈ ({p} : Set P) ∧ IsMaxOn L {p} q ∧ 0 < L q) ↔ 0 < L p := by
  constructor
  · rintro ⟨q, ⟨rfl : q = p, _, h⟩, _⟩
    exact h
  · intro h
    exact ⟨p, ⟨rfl, fun q hq ↦ le_of_eq (congrArg L (show q = p from hq)), h⟩,
      fun _ ht ↦ ht.1⟩

/-- A compatible held zero weight or a free one. -/
def valid (z k : ℕ) (hold : Option ℝ) : Prop :=
  ∀ w, hold = some w → w ∈ Icc (0 : ℝ) 1 ∧ 0 < bernoulli z k w

private theorem weight_spec {z k : ℕ} (hn : 0 < z + k)
    {hold : Option ℝ} (hv : valid z k hold) :
    chosenWeight z k hold ∈ weightDomain hold ∧ 0 < bernoulli z k (chosenWeight z k hold) := by
  cases hold with
  | some w =>
    obtain ⟨hw, hb⟩ := hv w rfl
    exact ⟨⟨hw, rfl⟩, hb⟩
  | none =>
    have h : 0 < (z : ℝ) + k := by exact_mod_cast hn
    have hw : zeroFraction z k ∈ Icc (0 : ℝ) 1 :=
      ⟨div_nonneg (Nat.cast_nonneg _) h.le, (div_le_one h).mpr (by simp)⟩
    have hm := (bernoulli_max_iff hn hw).mpr rfl
    have hh : (1/2 : ℝ) ∈ Icc (0 : ℝ) 1 := by constructor <;> norm_num
    exact ⟨hw, lt_of_lt_of_le (show 0 < bernoulli z k (1/2) from
      mul_pos (pow_pos (by norm_num) _) (pow_pos (by norm_num) _)) (hm hh)⟩

private theorem compatible {P : Type*} {z k : ℕ} {hold : Option ℝ}
    {L : P → ℝ} {t : P × ℝ} (hw : t.2 ∈ weightDomain hold) (hp : 0 < modified z k L t) :
    valid z k hold ∧ (k ≠ 0 → 0 < L t.1) := by
  have h : t.2 ∈ Icc (0 : ℝ) 1 := by
    cases hold with
    | none => exact hw
    | some w => exact hw.1
  have hb : 0 ≤ bernoulli z k t.2 :=
    mul_nonneg (pow_nonneg h.1 _) (pow_nonneg (sub_nonneg.mpr h.2) _)
  unfold modified at hp
  have hb' : 0 < bernoulli z k t.2 := hb.lt_of_ne fun e ↦ by
    rw [← e, zero_mul] at hp
    exact (lt_irrefl _) hp
  constructor
  · rintro w rfl
    exact (show t.2 = w from hw.2) ▸ And.intro h hb'
  · intro hk
    rw [ite_eq_right hk] at hp
    exact pos_of_mul_pos_right hp hb

/-- For a compatible fixed parent, the unique hurdle fit retains that
parent and uses the held weight or the observed fraction of zeros. -/
private theorem fixed_fit {P : Type*} {z k : ℕ} (hn : 0 < z + k)
    (L : P → ℝ) (p : P) (hp : k ≠ 0 → 0 < L p)
    {hold : Option ℝ} (hv : valid z k hold) :
    let D := ({p} : Set P) ×ˢ weightDomain hold
    let F := modified z k L
    (p, chosenWeight z k hold) ∈ D ∧
      ∀ t ∈ D, (IsMaxOn F D t ∧ 0 < F t) ↔ t = (p, chosenWeight z k hold) := by
  intro D F
  obtain ⟨hw, hb⟩ := weight_spec hn hv
  refine ⟨⟨rfl, hw⟩, ?_⟩
  rintro ⟨q, w⟩ ⟨hq, hq'⟩
  have eq : q = p := hq
  subst q
  let A := if k = 0 then 1 else L p
  have ha : 0 < A := by
    unfold A
    split_ifs with h
    · exact zero_lt_one
    · exact hp h
  have hmax : IsMaxOn F D (p, chosenWeight z k hold) := by
    rintro ⟨q, u⟩ ⟨hqp, hu⟩
    have he : q = p := hqp
    subst q
    apply mul_le_mul_of_nonneg_right _ ha.le
    cases hold with
    | none => exact (bernoulli_max_iff hn hw).mpr rfl hu
    | some s =>
      have he : u = s := hu.2
      subst u
      exact le_rfl
  constructor
  · rintro ⟨hm, _⟩
    have h : bernoulli z k (chosenWeight z k hold) * A ≤ bernoulli z k w * A :=
      hm (a := (p, chosenWeight z k hold)) ⟨rfl, hw⟩
    have hle := (mul_le_mul_iff_of_pos_right ha).mp h
    cases hold with
    | none =>
      have he := (bernoulli_max_iff hn hq').mp
        (fun u hu ↦ le_trans ((bernoulli_max_iff hn hw).mpr rfl hu) hle)
      exact Prod.ext rfl he
    | some s => exact Prod.ext rfl hq'.2
  · intro he
    rw [he]
    exact ⟨hmax, mul_pos hb ha⟩

/-- A positive maximum exists exactly for a compatible weight and positive
sample. When attained it is unique, including on the all-zero sample. -/
theorem fixed_modified {P : Type*} {z k : ℕ} (hn : 0 < z + k)
    (L : P → ℝ) (p : P) (hold : Option ℝ) :
    let D := ({p} : Set P) ×ˢ weightDomain hold
    let F := modified z k L
    ((∃ t ∈ D, IsMaxOn F D t ∧ 0 < F t) ↔
      valid z k hold ∧ (k ≠ 0 → 0 < L p)) ∧
    ∀ t ∈ D, IsMaxOn F D t → 0 < F t → t = (p, chosenWeight z k hold) := by
  intro D F
  have hc (t : P × ℝ) (ht : t ∈ D) (hp : 0 < F t) :
      valid z k hold ∧ (k ≠ 0 → 0 < L p) := by
    have h := compatible ht.2 hp
    rwa [show t.1 = p from ht.1] at h
  refine ⟨⟨?_, ?_⟩, ?_⟩
  · rintro ⟨t, ht, _, hp⟩
    exact hc t ht hp
  · rintro ⟨hv, hp⟩
    obtain ⟨ht, fit⟩ := fixed_fit hn L p hp hv
    exact ⟨_, ht, (fit _ ht).mpr rfl⟩
  · intro t ht hm hp
    obtain ⟨hv, hl⟩ := hc t ht hp
    exact ((fixed_fit hn L p hl hv).2 t ht).mp ⟨hm, hp⟩

open LogSeries

/-- The positive part on the public hurdle domain. At zero the
conditional law is concentrated on one. -/
noncomputable def positive {k : ℕ} (x : Fin k → ℕ) (θ : ℝ) : ℝ :=
  if θ = 0 then (if ∀ i, x i = 1 then 1 else 0)
  else exp ((k : ℝ) * logLik x θ)

def solves {k : ℕ} (x : Fin k → ℕ) (θ : ℝ) : Prop :=
  ((∀ i, x i = 1) ∧ θ = 0) ∨
    (1 < empiricalMean x ∧ θ ∈ Ioo (0 : ℝ) 1 ∧ modelMean (coordinate θ) = empiricalMean x)

private theorem positive_nonneg {k : ℕ} (x : Fin k → ℕ) (θ : ℝ) :
    0 ≤ positive x θ := by
  unfold positive
  split_ifs <;> positivity

private theorem positive_fit {k : ℕ} (hk : 0 < k) {x : Fin k → ℕ} (hx : ∀ i, 0 < x i) :
    (∃! θ, θ ∈ Ico (0 : ℝ) 1 ∧ solves x θ) ∧
    ∀ θ ∈ Ico (0 : ℝ) 1, IsMaxOn (positive x) (Ico 0 1) θ ↔ solves x θ := by
  have hk' : (0 : ℝ) < k := by exact_mod_cast hk
  by_cases h : ∀ i, x i = 1
  · have hm : empiricalMean x = 1 := by simp [empiricalMean, h, hk'.ne']
    have he : positive x 0 = 1 := by simp [positive, h]
    have hl (θ : ℝ) (hθ : θ ∈ Ioo (0 : ℝ) 1) : positive x θ < 1 := by
      have ht := log_lt_sub_one_of_pos (sub_pos.mpr hθ.2) (by linarith [hθ.1] : 1 - θ ≠ 1)
      have ht' : θ < -log (1 - θ) := by linarith
      have hlog := log_lt_log hθ.1 ht'
      rw [positive, ite_eq_right hθ.1.ne', exp_lt_one_iff]
      apply mul_neg_of_pos_of_neg hk'
      simpa [LogSeries.logLik, hm, h] using sub_neg.mpr hlog
    have hs (θ : ℝ) : solves x θ ↔ θ = 0 := by simp [solves, h, hm]
    refine ⟨⟨0, ⟨⟨le_rfl, zero_lt_one⟩, (hs _).mpr rfl⟩, fun t ht ↦ (hs t).mp ht.2⟩, ?_⟩
    intro θ hθ
    rw [hs]
    constructor
    · intro H
      by_contra hne
      have hle : positive x 0 ≤ positive x θ := H (a := 0) ⟨le_rfl, zero_lt_one⟩
      rw [he] at hle
      exact (hl θ ⟨lt_of_le_of_ne hθ.1 (Ne.symm hne), hθ.2⟩).not_ge hle
    · rintro rfl q hq
      change positive x q ≤ positive x 0
      rw [he]
      rcases hq.1.eq_or_lt with e | e
      · exact (congrArg (positive x) e.symm).le.trans he.le
      · exact (hl q ⟨e, hq.2⟩).le
  · have hm : 1 < empiricalMean x := by
      obtain ⟨j, hj⟩ := not_forall.mp h
      have hsum : ∑ _i : Fin k, (1 : ℝ) < ∑ i, (x i : ℝ) :=
        Finset.sum_lt_sum (fun i _ ↦ by exact_mod_cast hx i)
          ⟨j, Finset.mem_univ _, by exact_mod_cast (show 1 < x j by have := hx j; omega)⟩
      rw [empiricalMean, lt_div_iff₀ hk']
      simpa using hsum
    obtain ⟨⟨t, ht, hu⟩, fit⟩ := mle hm
    have hs (θ : ℝ) : solves x θ ↔ θ ∈ Ioo (0 : ℝ) 1 ∧
        modelMean (coordinate θ) = empiricalMean x := by simp [solves, h, hm]
    refine ⟨⟨t, ⟨⟨ht.1.1.le, ht.1.2⟩, (hs t).mpr ht⟩,
      fun q hq ↦ hu q ((hs q).mp hq.2)⟩, ?_⟩
    have he : positive x 0 = 0 := by simp [positive, h]
    have interior (q : ℝ) (hq : q ∈ Ioo (0 : ℝ) 1) :
        positive x q = exp ((k : ℝ) * logLik x q) := ite_eq_right hq.1.ne'
    intro θ hθ
    rw [hs]
    constructor
    · intro H
      have hpos : 0 < positive x θ :=
        lt_of_lt_of_le (by rw [interior t ht.1]; exact exp_pos _) (H (a := t) ⟨ht.1.1.le, ht.1.2⟩)
      have ho : θ ∈ Ioo (0 : ℝ) 1 := by
        refine ⟨lt_of_le_of_ne hθ.1 ?_, hθ.2⟩
        rintro rfl
        exact hpos.ne' he
      refine ⟨ho, (fit θ ho).mp ?_⟩
      intro q hq
      have hle : positive x q ≤ positive x θ := H ⟨hq.1.le, hq.2⟩
      rwa [interior q hq, interior θ ho, exp_le_exp, mul_le_mul_iff_right₀ hk'] at hle
    · rintro ⟨ho, heq⟩ q hq
      change positive x q ≤ positive x θ
      rcases hq.1.eq_or_lt with e | e
      · rw [← e, he]
        exact positive_nonneg x θ
      · rw [interior q ⟨e, hq.2⟩, interior θ ho, exp_le_exp, mul_le_mul_iff_right₀ hk']
        exact (fit θ ho).mpr heq ⟨e, hq.2⟩

/-- All positive-likelihood maximizers of the modified logarithmic series.
With no positive observations the shape is unrestricted. Otherwise there
is exactly one solution, including zero when every positive count is one. -/
theorem logseries_modified {z k : ℕ} (hn : 0 < z + k) (x : Fin k → ℕ)
    (hx : ∀ i, 0 < x i) (hold : Option ℝ) :
    let D := Ico (0 : ℝ) 1 ×ˢ weightDomain hold
    let F := modified z k (positive x)
    (k ≠ 0 → ∃! θ, θ ∈ Ico (0 : ℝ) 1 ∧ solves x θ) ∧
    ((∃ t ∈ D, IsMaxOn F D t ∧ 0 < F t) ↔ valid z k hold) ∧
    ∀ t ∈ D, (IsMaxOn F D t ∧ 0 < F t) ↔
      t.2 = chosenWeight z k hold ∧ 0 < bernoulli z k t.2 ∧ (k ≠ 0 → solves x t.1) := by
  intro D F
  have fit (t : ℝ × ℝ) (ht : t ∈ D) :
      (IsMaxOn F D t ∧ 0 < F t) ↔
        t.2 = chosenWeight z k hold ∧ 0 < bernoulli z k t.2 ∧ (k ≠ 0 → solves x t.1) := by
    obtain ⟨θ, w⟩ := t
    have hpos : k ≠ 0 → ∃ q ∈ Ico (0 : ℝ) 1, 0 < positive x q := by
      intro _
      refine ⟨1/2, by constructor <;> norm_num, ?_⟩
      rw [positive, ite_eq_right (by norm_num : (1/2 : ℝ) ≠ 0)]
      exact exp_pos _
    change (IsMaxOn (modified z k (positive x)) (Ico 0 1 ×ˢ weightDomain hold)
      (θ,w) ∧ 0 < modified z k (positive x) (θ,w)) ↔
      w = chosenWeight z k hold ∧ 0 < bernoulli z k w ∧ (k ≠ 0 → solves x θ)
    rw [modified_fit hn hold (fun q _ ↦ positive_nonneg x q) hpos ht.1 ht.2]
    refine and_congr_right fun _ ↦ and_congr_right fun _ ↦ ?_
    exact forall_congr' fun hk ↦ (positive_fit (Nat.pos_of_ne_zero hk) hx).2 θ ht.1
  have hs := fun hk : k ≠ 0 ↦ (positive_fit (Nat.pos_of_ne_zero hk) hx).1
  refine ⟨hs, ⟨?_, ?_⟩, fit⟩
  · rintro ⟨t, ht, _, hp⟩
    exact (compatible ht.2 hp).1
  intro hv
  obtain ⟨hw, hb⟩ := weight_spec hn hv
  by_cases hk : k = 0
  · have h : ((0 : ℝ), chosenWeight z k hold) ∈ D := ⟨⟨le_rfl, zero_lt_one⟩, hw⟩
    exact ⟨_, h, (fit _ h).mpr ⟨rfl, hb, fun he ↦ (he hk).elim⟩⟩
  · obtain ⟨θ, hθ, hsol⟩ := (hs hk).exists
    have h : (θ, chosenWeight z k hold) ∈ D := ⟨hθ, hw⟩
    exact ⟨_, h, (fit _ h).mpr ⟨rfl, hb, fun _ ↦ hsol⟩⟩

end UnivariateML.Hurdle
