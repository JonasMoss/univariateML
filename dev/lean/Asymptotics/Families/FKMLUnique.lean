module

public import UnivariateML.Generic.AEContactProduct
public import Asymptotics.Families.FKMLUniqueCore
public import Asymptotics.Families.FKMLUniqueMask
public import Asymptotics.Families.FKMLUniqueIdentify
public import Asymptotics.Families.FKMLUniqueMeasurable
public import Asymptotics.Families.FKMLUniqueUniform
public import Asymptotics.Families.TukeyUniqueUniform
import Mathlib.Tactic

/-!
# Generic uniqueness of FKML and classical Tukey lambda fits

Fix the counts and the held coordinates. A pair of distinct positive winners
requires a free location, a held scale and two uniform members, almost
everywhere in the distinct levels when their number exceeds twice the free
dimension. The fixed-scale statements describe the entire maximizing set.

## Deviations
Theorems use injective level vectors, allowing every ordering. They are
conditional on attainment and make no assertion about exceptional samples.
-/

set_option linter.style.header false

@[expose] public section
noncomputable section
open Set Filter MeasureTheory Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal UnivariateML.AEContact

namespace Asymptotics.FKMLUnique

variable {d n : ℕ} {D : Set Chart} {f : ℝ → Chart → ℝ} {w : Fin n → ℕ}


theorem ae_low (hd : d + d < n) (hw : ∀ i, 0 < w i)
    (hchart : ∃ φ : Sample d → Chart, AnalyticOnNhd ℝ φ univ ∧ D ⊆ range φ)
    (hD : IsLocallyClosed D)
    (hs : ∀ q ∈ D, 0 < q.1.2 ∧ q.2.1 ≤ 1 ∧ q.2.2 ≤ 1) :
    ∀ᵐ x ∂volume, ∀ q r, Wins density D w x q → Wins density D w x r →
      q = r ∨ (q.2 = (1,1) ∧ r.2 = (1,1)) := by
  have hend (q) (hq : q ∈ D) (y) (hy : 0 < density y q) :
      (q,y) ∈ inside ∨ y = q.1.1 + -(1 : ℝ) * q.1.2 ∨ y = q.1.1 + 1 * q.1.2 := by
    unfold density at hy
    split at hy
    next h => exact .inl ⟨(hs _ hq).1,h⟩
    split at hy
    next h =>
      right
      rcases h with h | h
      · left; simpa [sub_eq_add_neg] using h.2
      · right; simpa using h.2
    exact (lt_irrefl _ hy).elim
  filter_upwards [ae_pair hd hw hchart (density_measurable hD (fun q h ↦ (hs q h).1) w)
    (fun _ _ _ _ ↦ rfl) 1 hend] with x hx q r hq hr
  obtain ⟨y,hi,hj,he⟩ := hx q r hq hr
  exact identify_low (hs q hq.1.1).2 (hs r hr.1.1).2 hi hj he

theorem ae_high {a : ℝ} (ha : 1 < a) (hd : d + d < n) (hw : ∀ i, 0 < w i)
    (hchart : ∃ φ : Sample d → Chart, AnalyticOnNhd ℝ φ univ ∧ D ⊆ range φ)
    (hD : IsLocallyClosed D) (hs : ∀ q ∈ D, 0 < q.1.2 ∧ q.2 = (a,a)) :
    ∀ᵐ x ∂volume, ∀ q r, Wins high D w x q → Wins high D w x r →
      q = r ∨ a = 2 := by
  have h (q) (hq : q ∈ D) : 0 < q.1.2 ∧ q.2.1 = q.2.2 ∧ 1 < q.2.1 := by
    rw [(hs _ hq).2]
    exact ⟨(hs _ hq).1,rfl,ha⟩
  have hend (q) (hq : q ∈ D) (y) (hy : 0 < high y q) :
      (q,y) ∈ inside ∨ y = q.1.1 + -a⁻¹ * q.1.2 ∨ y = q.1.1 + a⁻¹ * q.1.2 := by
    obtain ⟨hp,he,ha'⟩ := h q hq
    have ht := (high_pos_iff he ha' hp).mp hy
    simpa [sub_eq_add_neg, div_eq_mul_inv, (hs q hq).2, mul_comm] using ht
  filter_upwards [ae_pair hd hw hchart (high_measurable hD h w)
    (fun q hq _ hi ↦ high_inside (h q hq).2.1 (h q hq).2.2 hi) a⁻¹ hend]
    with x hx q r hq hr
  obtain ⟨y,hi,hj,he⟩ := hx q r hq hr
  exact identify_high ha (hs q hq.1.1).2 (hs r hr.1.1).2 hi hj he

variable {m s a b : Option ℝ} {x : Sample n} {q r : Chart}

private theorem mid_allowed {u v : ℝ} (hu : u ∈ allowed m) (hv : v ∈ allowed m) :
    (u+v)/2 ∈ allowed m := by
  cases m with
  | none => trivial
  | some t =>
    change u = t at hu
    change v = t at hv
    change (u+v)/2 = t
    linarith

private theorem held_equal {u v : ℝ} (hm : m ≠ none)
    (hu : u ∈ allowed m) (hv : v ∈ allowed m) : u = v := by
  cases m with
  | none => contradiction
  | some t => exact (show u = t from hu).trans (show v = t from hv).symm

private theorem fixed_pair (hm : m ≠ none) (hs : s ≠ none)
    (hq : q.1.1 ∈ allowed m ∧ q.1.2 ∈ allowed s)
    (hr : r.1.1 ∈ allowed m ∧ r.1.2 ∈ allowed s) (he : q.2 = r.2) : q = r :=
  Prod.ext (Prod.ext (held_equal hm hq.1 hr.1) (held_equal hs hq.2 hr.2)) he

private theorem fkml_bounds (q : Chart) (hq : q ∈ fkmlSet m s a b) :
    0 < q.1.2 ∧ q.2.1 ≤ 1 ∧ q.2.2 ≤ 1 :=
  ⟨hq.1.1,hq.1.2.1.2,hq.1.2.2.2⟩

/-- All FKML masks. Distinct winners require a free center, a fixed scale
and two feasible uniforms. -/
theorem ae_fkml (hd : 2 * fkmlDim m s a b < n) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x ∂volume, Function.Injective x → ∀ q r,
      Wins density (fkmlSet m s a b) w x q → Wins density (fkmlSet m s a b) w x r →
      q = r ∨ (m = none ∧ s ≠ none ∧ q.2 = (1,1) ∧ r.2 = (1,1)) := by
  rw [two_mul] at hd
  filter_upwards [ae_low hd hw (fkmlSet_chart m s a b) (fkmlSet_locallyClosed m s a b)
    fkml_bounds] with x hx hxi q r hq hr
  rcases hx q r hq hr with he | ⟨hu,hv⟩
  · exact .inl he
  by_cases hs : s = none
  · subst s
    have hn : 2 ≤ n := by simp only [fkmlDim,freeDim] at hd; omega
    left
    refine uniform_unique hn hw hxi (D := fkmlSet m none a b) (fun z hz ↦ hz.1.1) ?_ hq hr hu hv
    intro p hp z hz hpu _ _ t ht _
    exact ⟨⟨ht, by norm_num, by norm_num⟩,⟨mid_allowed hp.2.1.1 hz.2.1.1,trivial⟩,
      hpu ▸ hp.2.2⟩
  by_cases hm : m = none
  · exact .inr ⟨hm,hs,hu,hv⟩
  exact .inl (fixed_pair hm hs hq.1.1.2.1 hr.1.1.2.1 (hu.trans hv.symm))

/-- When the uniform is feasible at held scale, its support constraints
describe every maximizer, including ties at the endpoints. -/
theorem fkml_fixed (hn : 2 ≤ n) (hw : ∀ i, 0 < w i) (hx : Function.Injective x)
    (hs : s ≠ none) (hq : Valid density (fkmlSet m s a b) x q) (hu : q.2 = (1,1)) :
    Wins density (fkmlSet m s a b) w x r ↔
      r ∈ fkmlSet m s a b ∧ r.2 = (1,1) ∧ ∀ i, |x i - r.1.1| ≤ r.1.2 := by
  rw [uniform_fixed hn hw hx fkml_bounds
    (fun _ hz ↦ held_equal hs hz.2.1.2 hq.1.2.1.2) hq hu]
  constructor
  · rintro ⟨hv,he⟩
    exact ⟨hv.1,he,((uniform_valid hv.1.1.1 he).mp hv).2⟩
  · rintro ⟨hr,he,hi⟩
    exact ⟨(uniform_valid hr.1.1 he).mpr ⟨hr,hi⟩,he⟩

/-- The held-shape convention includes the positive endpoints above one. -/
def tukeyDensity (a : Option ℝ) : ℝ → Chart → ℝ :=
  if 1 < a.getD 1 then high else density

private theorem tukey_bounds (ha : ¬ 1 < a.getD 1) (q) (hq : q ∈ tukeySet m s a) :
    0 < q.1.2 ∧ q.2.1 ≤ 1 ∧ q.2.2 ≤ 1 := by
  have h : q.2.1 ≤ 1 := by
    cases a with
    | none => exact (tukeySet_free_shape hq).1
    | some t => rw [(tukeySet_held_shape hq).1]; exact le_of_not_gt ha
  exact ⟨hq.1,h,hq.2.1 ▸ h⟩

private theorem tukey_high_bounds {t : ℝ} (q) (hq : q ∈ tukeySet m s (some t)) :
    0 < q.1.2 ∧ q.2 = (t,t) :=
  ⟨hq.1,Prod.ext (tukeySet_held_shape hq).1 (tukeySet_held_shape hq).2⟩

private theorem tukey_mid {t : ℝ} (hq : q ∈ tukeySet m none a) (hr : r ∈ tukeySet m none a)
    (hu : q.2 = (t,t)) {v : ℝ} (hv : 0 < v) :
    (((q.1.1 + r.1.1)/2,v),t,t) ∈ tukeySet m none a := by
  have he : q.2.1 = t := congrArg Prod.fst hu
  exact ⟨hv,rfl,mid_allowed hq.2.2.1 hr.2.2.1,trivial,he ▸ hq.2.2.2.2.1,
    he ▸ hq.2.2.2.2.2⟩

private theorem tukey_pair (hm : m ≠ none) (hs : s ≠ none)
    (hq : q ∈ tukeySet m s a) (hr : r ∈ tukeySet m s a) (he : q.2 = r.2) : q = r :=
  fixed_pair hm hs ⟨hq.2.2.1,hq.2.2.2.1⟩ ⟨hr.2.2.1,hr.2.2.2.1⟩ he

/-- Classical Tukey lambda, including every real held shape and the unbounded
lower branch when location is held. Both uniform parametrizations are explicit. -/
theorem ae_tukey (hd : 2 * tukeyDim m s a < n) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x ∂volume, Function.Injective x → ∀ q r,
      Wins (tukeyDensity a) (tukeySet m s a) w x q →
      Wins (tukeyDensity a) (tukeySet m s a) w x r →
      q = r ∨ (m = none ∧ s ≠ none ∧
        ((q.2 = (1,1) ∧ r.2 = (1,1)) ∨ (q.2 = (2,2) ∧ r.2 = (2,2)))) := by
  rw [two_mul] at hd
  unfold tukeyDensity
  split
  next ha =>
    cases a with
    | none => exact (lt_irrefl _ ha).elim
    | some t =>
      change 1 < t at ha
      filter_upwards [ae_high ha hd hw (tukeySet_chart m s (some t))
        (tukeySet_locallyClosed m s (some t)) tukey_high_bounds] with x hx _ q r hq hr
      rcases hx q r hq hr with he | rfl
      · exact .inl he
      have hu := (tukey_high_bounds _ hq.1.1).2
      have hv := (tukey_high_bounds _ hr.1.1).2
      by_cases hs : s = none
      · subst s
        left
        refine high_unique (by omega) hw tukey_high_bounds ?_ hq hr
        exact fun p hp z hz _ _ ht _ ↦ tukey_mid hp hz (tukey_high_bounds p hp).2 ht
      by_cases hm : m = none
      · exact .inr ⟨hm,hs,.inr ⟨hu,hv⟩⟩
      exact .inl (tukey_pair hm hs hq.1.1 hr.1.1 (hu.trans hv.symm))
  next ha =>
    filter_upwards [ae_low hd hw (tukeySet_chart m s a) (tukeySet_locallyClosed m s a)
      (tukey_bounds ha)] with x hx hxi q r hq hr
    rcases hx q r hq hr with he | ⟨hu,hv⟩
    · exact .inl he
    by_cases hs : s = none
    · subst s
      have hn : 2 ≤ n := by simp only [tukeyDim,freeDim] at hd; omega
      left
      refine uniform_unique hn hw hxi (D := tukeySet m none a) (fun _ hz ↦ hz.1)
        ?_ hq hr hu hv
      exact fun _ hp _ hz hpu _ _ _ ht _ ↦ tukey_mid hp hz hpu ht
    by_cases hm : m = none
    · exact .inr ⟨hm,hs,.inl ⟨hu,hv⟩⟩
    exact .inl (tukey_pair hm hs hq.1.1 hr.1.1 (hu.trans hv.symm))

/-- At fixed scale a feasible shape-one member wins, and so do exactly
the other support-compatible shape-one members. -/
theorem tukey_fixed (hn : 2 ≤ n) (hw : ∀ i, 0 < w i) (hx : Function.Injective x)
    (hs : s ≠ none) (hq : Valid (tukeyDensity a) (tukeySet m s a) x q) (hu : q.2 = (1,1)) :
    Wins (tukeyDensity a) (tukeySet m s a) w x r ↔
      r ∈ tukeySet m s a ∧ r.2 = (1,1) ∧ ∀ i, |x i - r.1.1| ≤ r.1.2 := by
  have ha : ¬ 1 < a.getD 1 := by
    cases a with
    | none => exact lt_irrefl _
    | some t =>
      have ht : t = 1 := (tukeySet_held_shape hq.1).1.symm.trans (congrArg Prod.fst hu)
      exact not_lt.mpr ht.le
  rw [tukeyDensity, ite_eq_right ha] at hq ⊢
  rw [uniform_fixed hn hw hx (tukey_bounds ha)
    (fun _ hz ↦ held_equal hs hz.2.2.2.1 hq.1.2.2.2.1) hq hu]
  constructor
  · rintro ⟨hv,he⟩
    exact ⟨hv.1,he,((uniform_valid hv.1.1 he).mp hv).2⟩
  · rintro ⟨hr,he,hi⟩
    exact ⟨(uniform_valid hr.1 he).mpr ⟨hr,hi⟩,he⟩

/-- Shape two has half the support radius of shape one at the same scale. -/
theorem tukey_fixed_two {σ : ℝ} :
    Wins (tukeyDensity (some 2)) (tukeySet m (some σ) (some 2)) w x r ↔
      r ∈ tukeySet m (some σ) (some 2) ∧ ∀ i, |x i - r.1.1| ≤ r.1.2 / 2 := by
  rw [tukeyDensity, ite_eq_left (by norm_num : 1 < (some (2 : ℝ)).getD 1)]
  rw [high_fixed (D := tukeySet m (some σ) (some 2)) tukey_high_bounds (s := σ) (fun _ hz ↦ hz.2.2.2.1)]
  by_cases hr : r ∈ tukeySet m (some σ) (some 2)
  · exact high_valid hr.1 (tukey_high_bounds _ hr).2
  exact iff_of_false (fun h ↦ hr h.1) (fun h ↦ hr h.1)

/-- Product formulation matching the FKML existence results at unit counts. -/
theorem fkml_wins_iff (hw : ∀ i, 0 < w i) :
    Wins density (fkmlSet m s a b) w x q ↔
      q ∈ fkmlSet m s a b ∧ 0 < ∏ i, density (x i) q ^ w i ∧
        IsMaxOn (fun z ↦ ∏ i, density (x i) z ^ w i) (fkmlSet m s a b) q :=
  wins_iff_product hw (fun _ h ↦ density_nonneg h.1)

/-- Product formulation for every Tukey shape, including positive contacts. -/
theorem tukey_wins_iff (hw : ∀ i, 0 < w i) :
    Wins (tukeyDensity a) (tukeySet m s a) w x q ↔
      q ∈ tukeySet m s a ∧ 0 < ∏ i, tukeyDensity a (x i) q ^ w i ∧
        IsMaxOn (fun z ↦ ∏ i, tukeyDensity a (x i) z ^ w i) (tukeySet m s a) q := by
  apply wins_iff_product hw
  intro z hz y
  unfold tukeyDensity
  split
  next ha =>
    cases a with
    | none => exact (lt_irrefl _ ha).elim
    | some t =>
      apply high_nonneg hz.2.1 _ hz.1
      rw [(tukeySet_held_shape hz).1]
      exact ha
  next =>
    by_cases h : (z,y) ∈ inside
    · exact (density_pos h).le
    have hn : ¬ ∃ u ∈ Ioo (0 : ℝ) 1, physical z u = y := fun he ↦ h ⟨hz.1,he⟩
    rw [density, dite_eq_right hn]
    have hs := hz.1
    split <;> positivity

end Asymptotics.FKMLUnique
