module
public import UnivariateML.Family.SichelDirections
public import UnivariateML.Family.SichelEscape
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Exact finite-sample Sichel attainment with coordinate holds

For a sample containing a positive count, attainment is equivalent to
some admissible fit matching or beating every accessible proper finite
face and, when at least two coefficients are free, every positive Poisson
law. Equality is sufficient. A maximizing sequence either has a finite
regular limit or admits a Poisson upper bound at infinity.

## Deviations

The criterion is a mathematical comparison, not a numerical procedure
for deciding inequalities or proving uniqueness. All-zero samples are
handled separately by Sichel.zero_no_max.
-/

namespace UnivariateML.Sichel
open MixedPoisson

noncomputable def fitLog (x : ℕ → ℕ) (n : ℕ) (p : Coeff) :=
  logLikelihood x n (param p)

noncomputable def boundaryLog (x : ℕ → ℕ) (n : ℕ) (q : Coeff) :=
  ∑ i ∈ Finset.range n, Real.log (boundaryMass (param q) (x i))

variable {H : Holds} {b p : Coeff} {x : ℕ → ℕ} {n : ℕ}

theorem boundaryMass_pos (hr : regular (param p)) (k : ℕ) :
    0 < boundaryMass (param p) k := by
  rw [shift_mass]
  exact div_pos (div_pos (regular_Z_pos (shift_regular hr k)) (regular_Z_pos hr)) (by positivity)

theorem boundaryLog_limit {u : ℕ → Coeff} (hu : ∀ n, param (u n) ∈ domain)
    (ht : Tendsto u atTop (𝓝 p)) (hp : regular (param p)) :
    Tendsto (fun j ↦ fitLog x n (u j)) atTop (𝓝 (boundaryLog x n p)) :=
  tendsto_finsetSum _ fun i _ ↦ (tendsto_boundaryMass hu ht hp (x i)).log
    (boundaryMass_pos hp _).ne'

theorem boundaryLog_eq (hp : param p ∈ domain) : boundaryLog x n p = fitLog x n p := by
  unfold boundaryLog fitLog logLikelihood
  exact Finset.sum_congr rfl fun _ _ ↦ congrArg Real.log (mass_eq hp _).symm

def Holds.dominates (H : Holds) (b : Coeff) (x : ℕ → ℕ) (n : ℕ) (p : Coeff) :=
  (∀ q, H.matchesAt b q → regular (param q) → param q ∉ domain →
    boundaryLog x n q ≤ fitLog x n p) ∧
  (H.twoFree → ∀ m > 0, (∑ i ∈ Finset.range n, Real.log (pmf m (x i))) ≤ fitLog x n p)

theorem Holds.dominates_of_max (hb : param b ∈ domain)
    (hmax : IsMaxOn (fitLog x n) (H.fits b) p) : H.dominates b x n p := by
  constructor
  · intro q hq hr _
    obtain ⟨u, hu, ht⟩ := approachable hb hq hr
    exact le_of_tendsto (boundaryLog_limit (fun j ↦ (hu j).2) ht hr)
      (.of_forall fun j ↦ hmax (hu j))
  · intro hf m hm
    obtain ⟨v, hv, ht⟩ := poisson_limit hb hf hm x n
    exact le_of_tendsto ht ((eventually_gt_atTop 0).mono fun t ht ↦ hmax (hv t ht))

private theorem fitLog_le (hp : param p ∈ domain) {i : ℕ} (hi : i < n) :
    fitLog x n p ≤ Real.log (mass (param p) (x i)) := by
  let _ := mix_probability hp
  have hmass (k : ℕ) : mass (param p) k ≤ 1 :=
    MixedPoisson.mass_le_one measurable_id (mix_ae_pos _) _
  have h := Finset.single_le_sum (f := fun a ↦ -Real.log (mass (param p) (x a)))
    (fun a _ ↦ neg_nonneg.mpr (Real.log_nonpos (mass_pos hp _).le (hmass _)))
    (Finset.mem_range.mpr hi)
  rwa [Finset.sum_neg_distrib, neg_le_neg_iff] at h

private theorem maximizing (hb : param b ∈ domain) (H : Holds) (x : ℕ → ℕ) (n : ℕ) :
    ∃ (L : ℝ) (u : ℕ → Coeff), (∀ q ∈ H.fits b, fitLog x n q ≤ L) ∧
      (∀ j, u j ∈ H.fits b) ∧ Tendsto (fun j ↦ fitLog x n (u j)) atTop (𝓝 L) := by
  let S := fitLog x n '' H.fits b
  have hne : S.Nonempty := ⟨_, b, H.mem hb, rfl⟩
  have hbd : BddAbove S := by
    refine ⟨0, ?_⟩
    rintro _ ⟨q, hq, rfl⟩
    let _ := mix_probability hq.2
    unfold fitLog logLikelihood
    exact Finset.sum_nonpos (s := Finset.range n) fun i _ ↦ Real.log_nonpos (mass_pos hq.2 (x i)).le
      (MixedPoisson.mass_le_one measurable_id (mix_ae_pos _) _)
  obtain ⟨w, _, ht, hw⟩ := exists_seq_tendsto_sSup hne hbd
  choose u hu he using hw
  exact ⟨sSup S, u, fun q hq ↦ le_csSup hbd ⟨q, hq, rfl⟩, hu,
    ht.congr' (.of_forall fun j ↦ (he j).symm)⟩

private theorem limit_fit {L : ℝ} {u : ℕ → Coeff} {s : ℕ → ℝ}
    (hu : ∀ j, u j ∈ H.fits b) (ht : Tendsto (fun j ↦ fitLog x n (u j)) atTop (𝓝 L))
    (hs : cellProfile u s) {i : ℕ} (hi : i < n) (hx : 0 < x i) :
    (∀ j, 0 < s j) ∧ L = ∑ a ∈ Finset.range n, Real.log (s (x a) / (x a).factorial) := by
  have hpos : 0 < s (x i) / (x i).factorial := by
    apply lt_of_lt_of_le (Real.exp_pos L)
    refine le_of_tendsto_of_tendsto ht.rexp (hs.mass (x i)) (.of_forall fun j ↦ ?_)
    exact (Real.exp_le_exp.mpr (fitLog_le (x := x) (hu j).2 hi)).trans_eq
      (Real.exp_log (mass_pos (hu j).2 _))
  have hx' : 0 < s (x i) := by
    rw [lt_div_iff₀ (by positivity), zero_mul] at hpos
    exact hpos
  have h := hs.positive (fun j ↦ (hu j).2) hx hx'
  refine ⟨h, tendsto_nhds_unique ht (tendsto_finsetSum _ (fun a _ ↦ ?_))⟩
  exact (hs.mass (x a)).log (div_pos (h _) (by positivity)).ne'

/-- Equality with a boundary comparison is allowed. If some interior
point improves on the witness, no maximizing sequence can escape. -/
theorem Holds.exists_iff (hb : param b ∈ domain) {i : ℕ} (hi : i < n) (hx : 0 < x i)
    (H : Holds) :
    (∃ p ∈ H.fits b, IsMaxOn (fitLog x n) (H.fits b) p) ↔
    ∃ p ∈ H.fits b, H.dominates b x n p := by
  refine ⟨fun ⟨p, hp, hmax⟩ ↦ ⟨p, hp, dominates_of_max hb hmax⟩, ?_⟩
  rintro ⟨p, hp, hdom⟩
  obtain ⟨L, v, hL, hv, htv⟩ := maximizing hb H x n
  have enough_bound (h : L ≤ fitLog x n p) :
      ∃ q ∈ H.fits b, IsMaxOn (fitLog x n) (H.fits b) q :=
    ⟨p, hp, fun q hq ↦ (hL q hq).trans h⟩
  obtain ⟨s, φ, hφ, hφs⟩ := exists_profile (fun j ↦ (hv j).2)
  obtain ⟨ψ, hψ, hsub⟩ := subsequence (v ∘ φ)
  let u := (v ∘ φ) ∘ ψ
  have hu (j : ℕ) : u j ∈ H.fits b := hv _
  have htu : Tendsto (fun j ↦ fitLog x n (u j)) atTop (𝓝 L) :=
    (htv.comp hφ.tendsto_atTop).comp hψ.tendsto_atTop
  have hs : cellProfile u s := fun j ↦ (hφs j).comp hψ.tendsto_atTop
  obtain ⟨hpos, he⟩ := limit_fit hu htu hs hi hx
  rcases hsub with ⟨q, ht⟩|⟨a, q, ha, hz, ht, hq⟩
  · have hr := hs.regular (fun j ↦ (hu j).2) hpos ht
    have hm := matches_limit hu ht
    have hval : L = boundaryLog x n q := tendsto_nhds_unique htu
      (boundaryLog_limit (fun j ↦ (hu j).2) ht hr)
    by_cases hq : param q ∈ domain
    · rw [boundaryLog_eq hq] at hval
      exact ⟨q, ⟨hm, hq⟩, fun r hr ↦ (hL r hr).trans_eq hval⟩
    exact enough_bound (hval.trans_le (hdom.1 q hm hr hq))
  obtain ⟨hpair, m, hm, hm'⟩ := hs.escape (fun j ↦ (hu j).2) hpos ha hz ht hq
  apply enough_bound
  rw [he]
  refine le_trans ?_ (hdom.2 (free_of_escape hu hz ht hpair) m hm)
  exact Finset.sum_le_sum fun j _ ↦ Real.log_le_log (div_pos (hpos _) (by positivity)) (hm' _)

end UnivariateML.Sichel
end
