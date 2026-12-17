module

public import Asymptotics.Families.LeftEMGEdgeFull

set_option linter.style.header false

/-!
# All global EMG maximizers on the localized sample

The feasible sharp model at the minimum strictly improves upon the truth
when the minimum exceeds its population endpoint. This excludes every
Gaussian tie. Finite EMG maximizers have the unique profiled rate, and
the hard branch has exactly one possible maximizer. Hence the entire
argmax set is the physical image of the profiled chart argmax set.

## Deviations

The reverse implication uses strict separation of the sample minimum
from the true endpoint, in addition to the finite-sample localization
hypotheses of the forward result.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGEdgeFull
open EMGRegular LeftEMGEdge LeftEMGEdgeSample Twopiece4GedProfilePath
open LeftEMGEdgeWindow LeftEMGEdgeRecovery

variable {n : ℕ} {e c : ℝ} {y : Fin n → ℝ}

noncomputable def physical (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (p : Point) : Model :=
  decode c hn y (liftPoint n (mean c hn y) p)

noncomputable def hardValue (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) : ℝ :=
  n * (log c + bulk (mean c hn y) 0 (mean c hn y)⁻¹)

theorem physical_value (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {p : Point} (hp : p ∈ insert 0 (chart n)) :
    likelihood y (physical c hn y p) = hardValue c hn y + objective c hn y p := by
  rw [physical, decode_value]
  exact (raw_profile hc hn hm hp).2

theorem physical_feasible (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {p : Point} (hp : p ∈ insert 0 (chart n)) :
    physical c hn y p ∈ feasible hn y :=
  decode_feasible hc hn y (raw_profile hc hn hm hp).1

theorem physical_global (hc : 0 < c) (hn : 0 < n) (he : e ≤ first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y)
    {p : Point} (hp : p ∈ insert 0 (chart n))
    (hmax : IsMaxOn (objective c hn y) (insert 0 (chart n)) p) :
    physical c hn y p ∈ feasible hn y ∧
    IsMaxOn (likelihood y) (feasible hn y) (physical c hn y p) := by
  refine ⟨physical_feasible hc hn hm hp, fun z hz ↦ ?_⟩
  apply ((global_max hc hn he hm hfar).2 hz).trans
  have hf := (fit_spec c hn y).1
  change likelihood y (physical c hn y (fit c n y)) ≤ _
  rw [physical_value hc hn hm hf, physical_value hc hn hm hp]
  exact add_le_add_right (hmax hf) _

theorem truth_lt_contact (hc : 0 < c) (hn : 0 < n) (he : e < first hn y) :
    likelihood y (.hard e c) < likelihood y (.hard (first hn y) c) := by
  have h (i : Fin n) : log c - c * (y i - e) < log c - c * (y i - first hn y) :=
    sub_lt_sub_left (mul_lt_mul_of_pos_left (sub_lt_sub_left he _) hc) _
  exact Finset.sum_lt_sum (fun i _ ↦ (h i).le)
    ⟨⟨0,hn⟩, Finset.mem_univ _, h _⟩

theorem global_raw (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hfar : FarLoss e c y) {z : Model} (hz : z ∈ feasible hn y)
    (hmax : IsMaxOn (likelihood y) (feasible hn y) z) :
    ∃ q ∈ rawChart n, IsMaxOn (raw c hn y) (rawChart n) q ∧ z = decode c hn y q := by
  rcases reduction hc hn he.le hfar hz with ⟨q,hq,rfl⟩|hl
  · refine ⟨q,hq,?_,rfl⟩
    intro r hr
    change raw c hn y r ≤ raw c hn y q
    rw [← decode_value, ← decode_value]
    exact hmax (decode_feasible hc hn y hr)
  have hnew := hmax (show Model.hard (first hn y) c ∈ feasible hn y from ⟨le_rfl, hc⟩)
  exact False.elim ((truth_lt_contact hc hn he).not_ge (hnew.trans hl))

theorem mean_identity (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    (∑ i, c * (y i - first hn y)) = (n : ℝ) * mean c hn y := by
  rw [mean, mul_div_cancel₀ _ (Nat.cast_pos.mpr hn).ne']

theorem hard_identified (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {L a : ℝ} (hL : L ≤ first hn y) (ha : 0 < a)
    (hmax : IsMaxOn (likelihood y) (feasible hn y) (.hard L a)) :
    L = first hn y ∧ a = c * (mean c hn y)⁻¹ := by
  have h0 : 0 < mean c hn y := by linarith
  have h := sharp_max hn y hc h0 (mean_identity c hn y) (div_pos ha hc) hL
  rw [mul_div_cancel₀ _ hc.ne'] at h
  have hbest := hmax (physical_feasible hc hn hm
    (show (0 : Point) ∈ insert 0 (chart n) from Or.inl rfl))
  change likelihood y (physical c hn y 0) ≤ likelihood y (.hard L a) at hbest
  rw [physical_value hc hn hm (Or.inl rfl)] at hbest
  have hzero : objective c hn y 0 = 0 := by simp [objective]
  rw [hzero, add_zero] at hbest
  obtain ⟨hL', ha'⟩ := h.2.mp (le_antisymm h.1 hbest)
  exact ⟨hL', by rw [← ha', mul_div_cancel₀ _ hc.ne']⟩

theorem physical_zero (c : ℝ) (hn : 0 < n) (hm : 0 < mean c hn y) :
    physical c hn y 0 = .hard (first hn y) (c * (mean c hn y)⁻¹) := by
  unfold physical liftPoint
  simp [decode, rate_zero hm]

theorem global_physical (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y)
    {z : Model} (hz : z ∈ feasible hn y) (hmax : IsMaxOn (likelihood y) (feasible hn y) z) :
    ∃ p ∈ insert 0 (chart n), z = physical c hn y p := by
  obtain ⟨⟨p,a⟩, ⟨ha,hp|⟨ht,hx⟩⟩, hraw, rfl⟩ := global_raw hc hn he hfar hz hmax
  · change 0 < a at ha
    change p ∈ chart n at hp
    have hu : 0 < mean c hn y - p.1 / n := by
      have hd := (div_le_iff₀ (Nat.cast_pos.mpr hn : (0 : ℝ) < n)).mpr
        (show p.1 ≤ (1 / 40 : ℝ) * n by linarith only [hp.2])
      linarith
    refine ⟨p, Or.inr hp, ?_⟩
    suffices h : a = rate (mean c hn y - p.1 / n) (p.2 / n) by rw [h]; rfl
    by_contra hne
    have h := hraw (raw_profile hc hn hm (p := p) (Or.inr hp)).1
    change raw c hn y (liftPoint n (mean c hn y) p) ≤ raw c hn y (p, a) at h
    unfold liftPoint at h
    simp only [raw, ite_eq_left hp.1] at h
    exact (sample_profile_strict hn y hc hp.1 hu (mean_identity c hn y) ha hne).not_ge h
  · change 0 < a at ha
    change p.2 = 0 at ht
    change p.1 ≤ 0 at hx
    have hL : first hn y + p.1 / (n * c) ≤ first hn y :=
      add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg hx (by positivity))
    refine ⟨0, Or.inl rfl, ?_⟩
    simp only [decode, ht, lt_self_iff_false, ite_false] at hmax ⊢
    obtain ⟨hL',ha'⟩ := hard_identified hc hn hm hL (mul_pos hc ha) hmax
    rw [hL',ha', physical_zero c hn (by linarith)]

theorem global_iff (hc : 0 < c) (hn : 0 < n) (he : e < first hn y)
    (hm : 19 / 20 ≤ mean c hn y) (hfar : FarLoss e c y) (z : Model) :
    z ∈ feasible hn y ∧ IsMaxOn (likelihood y) (feasible hn y) z ↔
      ∃ p ∈ insert 0 (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p ∧
        z = physical c hn y p := by
  constructor
  · rintro ⟨hz, hmax⟩
    obtain ⟨p,hp,rfl⟩ := global_physical hc hn he hm hfar hz hmax
    refine ⟨p,hp,?_,rfl⟩
    intro q hq
    have h := hmax (physical_feasible hc hn hm hq)
    change likelihood y (physical c hn y q) ≤ likelihood y (physical c hn y p) at h
    rw [physical_value hc hn hm hq, physical_value hc hn hm hp] at h
    exact le_of_add_le_add_left h
  · rintro ⟨p,hp,hmax,rfl⟩
    exact physical_global hc hn he.le hm hfar hp hmax

#print axioms global_iff

end Asymptotics.LeftEMGEdgeFull
