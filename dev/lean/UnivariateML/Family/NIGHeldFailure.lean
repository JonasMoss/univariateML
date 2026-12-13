module

public import UnivariateML.Family.NIGHeldCriterion
import all UnivariateML.Family.NIGHeldCriterion
import all UnivariateML.Family.NIGFaces
import Mathlib.Topology.Order.IsLUB
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Winning NIG escapes at a held location

For each tilt mask we test unboundedness, classify arbitrary escaping
maximizing sequences and specialize to equal positive absolute residuals.
At fixed tilt a mismatched constant sample can be treated by adjoining a
reflection. Its likelihood is competitive exactly when the density at
the common observation stays bounded below.

## Deviations

We work with ordinary likelihoods and classify winning escapes up to
subsequences. The third-mass value uses the held contact envelope indexed
by positive shape-scale product, as in NIGHeldCriterion.
-/

@[expose] public section

namespace UnivariateML.NIGHeldFailure

open Real Set Filter Finset
open scoped Topology
open NIG2Escape NIG2Criterion NIG3Criterion NIG2SequentialCompactness NIGCollapse
open NIGHeldCriterion

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {z : ℝ} {B : Option ℝ} {u : ℕ → Param} {L : ℝ}

private lemma no_atom (h : ∀ i, x i ≠ z) : multiplicity x z = 0 := by
  unfold NIGCollapse.multiplicity
  simp [h]

private lemma off_location (hn : 0 < n) (hm : 2 * multiplicity x z ≤ n) : ∃ i, x i ≠ z := by
  by_contra! he
  have : multiplicity x z = n := by unfold NIGCollapse.multiplicity; simp [he]
  omega

private lemma reflected (a b d y : ℝ) :
    density a b d (-y) = density a b d y * exp (-2 * b * y) := by
  unfold density NIGExponent.exponent NIGExponent.q
  rw [neg_sq, mul_assoc, ← exp_add]
  congr 2
  ring

/-- A competitive likelihood on constant data gives a competitive
likelihood on the pair consisting of the observation and its reflection. -/
private lemma constant_competitive (hn : 0 < n) {c b ε : ℝ} (hc : c ≠ z)
    (hx : ∀ i, x i = c) (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ domain z (some b)) (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hu : escapes (domain z (some b)) u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ l > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 l) ∧ Trace x (u ∘ φ) l := by
  let y : Fin 2 → ℝ := ![c, 2*z-c]
  have hy : multiplicity y z = 0 := by
    apply no_atom
    intro i
    fin_cases i <;> simp [y] <;> grind
  have hdiff : y 0 ≠ y 1 := by simp [y]; grind
  obtain ⟨i, j, hij⟩ : ∃ i j, y i < y j := by
    rcases hdiff.lt_or_gt with h | h
    · exact ⟨0, 1, h⟩
    · exact ⟨1, 0, h⟩
  have hm : safe y z (some b) := by simp [safe, hy]
  let η := min ε 1
  have hη : 0 < η := by unfold η; positivity
  have hpair : ∀ᶠ k in atTop, η * (η * exp (-2*b*(c-z))) ≤ joint y (u k) := by
    filter_upwards [hp, tilt_eq hp rfl, hL] with k hk hb hl
    have hd : 0 < density (u k).1 b (u k).2.2.1 (c-z) :=
      NIGFaces.density_pos ((abs_nonneg _).trans_lt hk.1.2) hk.1.1
    have hpow : ε ≤ density (u k).1 b (u k).2.2.1 (c-z) ^ n := by
      simpa [joint, likelihood, hx, hb, hk.2.1] using hl
    have hlo : η ≤ density (u k).1 b (u k).2.2.1 (c-z) := by
      rcases le_total (density (u k).1 b (u k).2.2.1 (c-z)) 1 with h | h
      · exact (min_le_left _ _).trans (hpow.trans (pow_le_of_le_one hd.le h hn.ne'))
      · exact (min_le_right _ _).trans h
    simp only [joint, likelihood, Fin.prod_univ_two, y, Matrix.cons_val_zero,
      Matrix.cons_val_one, hb, hk.2.1, show 2*z-c-z = -(c-z) by ring, reflected]
    gcongr
  obtain ⟨φ, hφ, l, _, _, ht⟩ := competitive (x := y) ⟨0, hc⟩ hij hm
    (by positivity) hp hpair hu
  have hp' := hφ.tendsto_atTop.eventually hp
  have hl' := hφ.tendsto_atTop.eventually hL
  refine ⟨φ, hφ, ?_⟩
  cases ht with
  | normal κ m hk hd _ =>
    have ht := tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hd (x i)
    exact ⟨_, he.trans_le (ge_of_tendsto ht hl'), ht, .normal κ m hk hd rfl⟩
  | boundedShape a b' d v ha hb hd hα hβ hδ hμ hf _ =>
    have ht := tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hf (x i)
    exact ⟨_, he.trans_le (ge_of_tendsto ht hl'), ht,
      .boundedShape a b' d v ha hb hd hα hβ hδ hμ hf rfl⟩
  | inverseGaussian _ _ _ _ _ _ _ ha _ ht _ _ =>
    exact nomatch free_of_gap hp' ha ht
  | halfMass v _ _ _ hm _ _ _ _ _ hμ _ _ _ =>
    rw [location_eq hp' hμ, hy] at hm
    omega
  | thirdMass v _ _ _ _ hm _ _ hμ _ _ _ _ _ =>
    rw [location_eq hp' hμ, hy] at hm
    omega

def Safe (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ) : Prop :=
  safe x z B ∧ (B = none → ∃ i j, x i < x j)

private lemma extract (hn : 0 < n) (hs : Safe x z B) {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ domain z B) (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hu : escapes (domain z B) u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ l > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 l) ∧ Trace x (u ∘ φ) l := by
  obtain ⟨i, hi⟩ := off_location hn hs.1.1
  by_cases h : ∃ i j, x i < x j
  · obtain ⟨j, k, hjk⟩ := h
    exact competitive ⟨i, hi⟩ hjk hs.1 he hp hL hu
  cases B with
  | none => exact (h (hs.2 rfl)).elim
  | some b =>
    push Not at h
    exact constant_competitive hn hi (fun j ↦ le_antisymm (h i j) (h j i)) he hp hL hu

theorem bounded (hn : 0 < n) (hs : Safe x z B) : BddAbove (joint x '' domain z B) := by
  have hc : ContinuousOn (joint x) (domain z B) := (joint_continuousOn x).mono fun _ hp ↦ hp.1
  apply bddAbove_of_finiteCompetitiveEscapes hc
  intro u ε he hp hL hu
  obtain ⟨φ, hφ, l, _, hl, _⟩ := extract hn hs he hp hL hu
  exact ⟨φ, hφ, l, hl⟩

private lemma constant_unbounded (hn : 0 < n) {c : ℝ} (hx : ∀ i, x i = c) :
    ¬ BddAbove (joint x '' domain z none) := by
  rintro ⟨M, hM⟩
  let r := |M| + 1
  have hr : 1 ≤ r := by unfold r; linarith [abs_nonneg M]
  have hk : 0 < 2 * π * r ^ 2 := by
    have : 0 < r := by linarith
    positivity
  have hb := face_le x z none (C := M) (fun p hp ↦ hM (mem_image_of_mem _ hp))
    (.normal (2 * π * r ^ 2) c hk (by simp))
  have h : r ^ n ≤ M := by
    simpa [hx, mul_div_cancel_left₀ _ (by positivity : 2 * π ≠ 0),
      sqrt_sq (by linarith : 0 ≤ r)] using hb
  exact (lt_of_le_of_lt (le_abs_self M) (lt_add_one |M|)).not_ge
    ((le_self_pow₀ hr hn.ne').trans h)

theorem bounded_iff (hn : 0 < n) : BddAbove (joint x '' domain z B) ↔ Safe x z B := by
  refine ⟨fun h ↦ ?_, bounded hn⟩
  obtain ⟨M, hM⟩ := h
  have hb (p) (hp : p ∈ domain z B) : joint x p ≤ M := hM (mem_image_of_mem _ hp)
  refine ⟨⟨?_, ?_⟩, ?_⟩
  · by_contra! hm
    let b := B.getD 0
    have ha := lt_add_one |b|
    obtain ⟨d, hd, hgt⟩ := half_mass_collapse x z _ b ha hm M
    exact hgt.not_ge (hb (|b| + 1, b, d, z) ⟨⟨hd.1, ha⟩, rfl, by cases B <;> simp [allowed, b]⟩)
  · intro hf he
    by_contra! hm
    obtain ⟨p, hp, hz, hgt⟩ := NIGHeldThird.unbounded x he hm M
    exact hgt.not_ge (hb p ⟨hp, hz, Or.inl hf⟩)
  · rintro rfl
    by_contra! h
    let i : Fin n := ⟨0, hn⟩
    exact constant_unbounded (z := z) (x := x) (c := x i) hn
      (fun j ↦ le_antisymm (h i j) (h j i)) ⟨M, hM⟩

variable (x z)

/-- With the tilt held, an off-center constant sample is bounded. -/
theorem beta_mu_unbounded_iff (b : ℝ) (hn : 0 < n) :
    ¬ BddAbove (joint x '' domain z (some b)) ↔ n < 2 * multiplicity x z := by
  simp [bounded_iff hn, Safe, safe]

/-- With the tilt free, a constant sample can concentrate at any location. -/
theorem mu_unbounded_iff (hn : 0 < n) :
    ¬ BddAbove (joint x '' domain z none) ↔
      (∃ c, ∀ i, x i = c) ∨ n < 2 * multiplicity x z ∨
        (extreme x z ∧ n < 3 * multiplicity x z) := by
  rw [bounded_iff hn]
  constructor
  · intro h
    by_contra! hs
    apply h
    refine ⟨⟨hs.2.1, fun _ he ↦ hs.2.2 he⟩, fun _ ↦ ?_⟩
    by_contra! he
    let i : Fin n := ⟨0, hn⟩
    obtain ⟨j, hj⟩ := hs.1 (x i)
    exact hj (le_antisymm (he i j) (he j i))
  · rintro (⟨c, hc⟩ | h | ⟨he, h⟩) hs
    · obtain ⟨i, j, hij⟩ := hs.2 rfl
      exact hij.ne ((hc i).trans (hc j).symm)
    · exact h.not_ge hs.1.1
    · exact h.not_ge (hs.1.2 rfl he)

variable {x z}

/-- Along this subsequence all densities have a normal limit with the
required center, and the joint limiting value is the normal likelihood. -/
def Normal (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ) (u : ℕ → Param) (L : ℝ) : Prop :=
  ∃ κ c : ℝ, 0 < κ ∧ (∀ b, B = some b → c = z + b / κ) ∧
    (∀ y : ℝ, Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y - (u k).2.2.2))
      atTop (𝓝 (√(κ / (2 * π)) * exp (-(κ * (y - c) ^ 2 / 2))))) ∧
    L = ∏ i, √(κ / (2 * π)) * exp (-(κ * (x i - c) ^ 2 / 2))

/-- A retained trace, with equality at the face value. Only the free-tilt
mask permits an IG limit or a third-mass contact. -/
inductive Winner (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ) (u : ℕ → Param) (L : ℝ) : Prop
  | normal (h : Normal x z B u L)
  | ig (s h t : ℝ) (hf : B = none) (hs : s = 1 ∨ s = -1) (hh : 0 < h) (ht : 0 < t)
      (ha : Tendsto (fun k ↦ (u k).1) atTop atTop)
      (hgap : Tendsto (fun k ↦ (u k).1 - |(u k).2.1|) atTop (𝓝 t))
      (hd : ∀ y : ℝ, Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y - (u k).2.2.2))
        atTop (𝓝 (NIGFaces.igDensity h t (s * (y - z)))))
      (he : L = ∏ i, NIGFaces.igDensity h t (s * (x i - z)))
  | half (a b : ℝ) (hm : n = 2 * multiplicity x z) (ha : 0 ≤ a) (hb : |b| ≤ a)
      (hc : allowed B b) (hα : Tendsto (fun k ↦ (u k).1) atTop (𝓝 a))
      (hβ : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b))
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
      (he : L = halfValue x z a b)
  | third (a : ℝ) (hf : B = none) (hx : extreme x z) (hm : n = 3 * multiplicity x z)
      (ha : 0 < a) (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
      (hh : Tendsto (fun k ↦ (u k).1 * (u k).2.2.1 ^ 2) atTop (𝓝 0))
      (he : L = NIGHeldThird.value x z a)

theorem Winner.face (hw : Winner x z B u L) : Face x z B L := by
  cases hw with
  | normal h =>
    obtain ⟨κ, c, hk, hc, _, rfl⟩ := h
    exact .normal κ c hk hc
  | ig s h t hf hs hh ht _ _ _ he => exact he.symm ▸ Face.ig s h t hf hs hh ht
  | half a b hm ha hb hc _ _ _ he => exact he.symm ▸ Face.half a b hm ha hb hc
  | third a hf hx hm ha _ _ _ he => exact he.symm ▸ Face.third a hf hx hm ha

private theorem of_trace (hn : 0 < n) (hi : ∃ i, x i ≠ z)
    (hp : ∀ᶠ k in atTop, u k ∈ domain z B) (hpos : 0 < L)
    (hl : Tendsto (joint x ∘ u) atTop (𝓝 L)) (h : Trace x u L)
    (hbnd : ∀ p ∈ domain z B, joint x p ≤ L) : Winner x z B u L := by
  have hz := hp.mono fun _ hk ↦ hk.2.1
  cases h with
  | normal κ c hk hd he =>
    exact .normal ⟨κ, c, hk, fun b hb ↦ NIGHeldNormal.center_eq hk hz (tilt_eq hp hb) hd, hd, he⟩
  | boundedShape a b d y ha hb hd _ hβ _ hμ _ he =>
    have := location_eq hp hμ
    subst y
    obtain ⟨p, hp', ⟨hz', hb'⟩, hlt⟩ := bounded_shape_excluded_held (z := z) x hn ha hb hd
    exact ((he.trans_lt hlt).not_ge (hbnd p ⟨hp', hz', hb'.symm ▸ limit_held hp hβ⟩)).elim
  | inverseGaussian s h t y hs hh ht ha hμ hgap hd he =>
    have := location_eq hp hμ
    subst y
    have hf := free_of_gap hp ha hgap
    rcases ht.eq_or_lt with rfl | ht
    · obtain ⟨p, hp', hz', hlt⟩ := levy_excluded_held (z := z) x hn hs hh
      exact ((he.trans_lt hlt).not_ge (hbnd p ⟨hp', hz', Or.inl hf⟩)).elim
    · exact .ig s h t hf hs hh ht ha hgap hd he
  | halfMass y a b v hm ha hb hα hβ hδ hμ _ _ hu =>
    have := location_eq hp hμ
    subst y
    have hc := limit_held hp hβ
    exact .half a b hm ha hb hc hα hβ hδ (hu.antisymm
      (face_le x z B hbnd (.half a b hm ha hb hc)))
  | thirdMass y s T hs hside hm ha hd hμ hh hT ht hr _ =>
    have := location_eq hp hμ
    subst y
    have he : extreme x z := by
      rcases hs with rfl | rfl
      · exact Or.inl fun i ↦ sub_nonneg.mp (by simpa using hside i)
      · exact Or.inr fun i ↦ sub_nonpos.mp (by simpa using hside i)
    obtain ⟨a, ha', hu⟩ := NIGHeldThird.upper x hi (hp.mono fun _ hk ↦ hk.1)
      hz hpos hl hs hside hm ha hd hμ hh hT ht hr
    have hf := free_of_gap hp ha ht
    exact .third a hf he hm ha' ha hd hh (hu.antisymm
      (face_le x z B hbnd (.third a hf he hm ha')))

/-- Any maximizing escape (also in a tie with an attained maximum) has a
subsequence reaching a retained face at exactly the feasible supremum. -/
theorem winning_subsequence (hn : 0 < n) (hb : BddAbove (joint x '' domain z B))
    (hp : ∀ᶠ k in atTop, u k ∈ domain z B) (hu : escapes (domain z B) u)
    (hl : Tendsto (joint x ∘ u) atTop (𝓝 (sSup (joint x '' domain z B)))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Winner x z B (u ∘ φ) (sSup (joint x '' domain z B)) := by
  let M := sSup (joint x '' domain z B)
  have hM (p) (hp : p ∈ domain z B) : joint x p ≤ M := le_csSup hb (mem_image_of_mem _ hp)
  have hs := (bounded_iff hn).mp hb
  obtain ⟨v, hv, hv'⟩ := normal_exists x z B
  have hpos : 0 < M := hv.trans_le (face_le x z B hM hv')
  have hlo : ∀ᶠ k in atTop, M / 2 ≤ joint x (u k) :=
    (hl.eventually (eventually_gt_nhds (half_lt_self hpos))).mono fun _ hk ↦ hk.le
  obtain ⟨φ, hφ, l, _, hlim, ht⟩ := extract hn hs (half_pos hpos) hp hlo hu
  have heq : l = M := tendsto_nhds_unique hlim (hl.comp hφ.tendsto_atTop)
  subst l
  exact ⟨φ, hφ, of_trace hn (off_location hn hs.1.1) (hφ.tendsto_atTop.eventually hp)
    hpos hlim ht hM⟩

/-- A bounded failure is witnessed by an escaping sequence of feasible
parameters whose limiting likelihood strictly beats every feasible point. -/
def StrictEscape (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ) (u : ℕ → Param) (L : ℝ) : Prop :=
  (∀ k, u k ∈ domain z B) ∧ escapes (domain z B) u ∧ Tendsto (joint x ∘ u) atTop (𝓝 L) ∧
    0 < L ∧ IsLUB (joint x '' domain z B) L ∧ ∀ p ∈ domain z B, joint x p < L

theorem strict_escape (hn : 0 < n) (hb : BddAbove (joint x '' domain z B))
    (hfail : ¬ ∃ p ∈ domain z B, IsMaxOn (joint x) (domain z B) p) :
    ∃ u L, StrictEscape x z B u L ∧ Winner x z B u L := by
  let D := domain z B
  let M := sSup (joint x '' D)
  let b := B.getD 0
  have hD : D.Nonempty := ⟨(|b|+1, b, 1, z), ⟨one_pos, lt_add_one _⟩, rfl,
    by cases B <;> simp [b, allowed]⟩
  have hM : IsLUB (joint x '' D) M := isLUB_csSup (hD.image _) hb
  have hlt (p) (hp : p ∈ D) : joint x p < M := by
    by_contra! he
    exact hfail ⟨p, hp, fun q hq ↦ (hM.1 (mem_image_of_mem _ hq)).trans he⟩
  obtain ⟨v, hv, hv'⟩ := normal_exists x z B
  have hpos : 0 < M := hv.trans_le (face_le x z B (fun _ hp ↦ (hlt _ hp).le) hv')
  obtain ⟨w, _, hw, hmw⟩ := exists_seq_tendsto_sSup (hD.image (joint x)) hb
  choose u hu hju using hmw
  have hl : Tendsto (joint x ∘ u) atTop (𝓝 M) := hw.congr fun k ↦ (hju k).symm
  have he : escapes D u := by
    rintro ⟨p, hp, φ, hφ, ht⟩
    have hwithin := tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ht
      (s := feasible) (Eventually.of_forall fun k ↦ (hu (φ k)).1)
    exact (hlt p hp).ne (tendsto_nhds_unique
      (((joint_continuousOn x) p hp.1).tendsto.comp hwithin) (hl.comp hφ.tendsto_atTop))
  obtain ⟨φ, hφ, ht⟩ := winning_subsequence hn hb (Eventually.of_forall hu) he hl
  refine ⟨u ∘ φ, M, ⟨fun k ↦ hu (φ k), ?_, hl.comp hφ.tendsto_atTop, hpos, hM, hlt⟩, ht⟩
  rintro ⟨p, hp, ψ, hψ, hu'⟩
  exact he ⟨p, hp, φ ∘ ψ, hφ.comp hψ, hu'⟩

private theorem normal_of_equal (hn : 0 < n) {d : ℝ} (hd : 0 < d)
    (hx : ∀ i, |x i - z| = d) (hfree : B = none → ∃ i j, x i < x j)
    (hpos : 0 < L) (hw : Winner x z B u L) : Normal x z B u L := by
  have hm : multiplicity x z = 0 :=
    no_atom fun i he ↦ hd.ne' (by simpa [he] using (hx i).symm)
  cases hw with
  | normal h => exact h
  | half _ _ he | third _ _ _ he => omega
  | ig s h t hf hs _ _ _ _ _ he =>
    obtain ⟨i, j, hij⟩ := hfree hf
    have hside (k : Fin n) : 0 < s * (x k - z) := by
      by_contra hno
      apply hpos.ne'
      rw [he]
      exact Finset.prod_eq_zero (mem_univ k) (by simp [NIGFaces.igDensity, hno])
    have heq (k : Fin n) : s * (x k - z) = d := by
      rw [← abs_of_pos (hside k), abs_mul, hx]
      rcases hs with rfl | rfl <;> simp
    have hne : s ≠ 0 := by rcases hs with rfl | rfl <;> norm_num
    exact (hij.ne (sub_left_inj.mp (mul_left_cancel₀ hne ((heq i).trans (heq j).symm)))).elim

/-- On the equal-distance slice, every finite candidate admits a strict
improvement. The two-sided support excludes both threshold IG orientations
when tilt is free, and the held location carries no atom. -/
theorem equal_distance (hn : 0 < n) {d : ℝ} (hd : 0 < d)
    (hx : ∀ i, |x i - z| = d) (hfree : B = none → ∃ i j, x i < x j) :
    ∃ u L, StrictEscape x z B u L ∧ Normal x z B u L := by
  have hm : multiplicity x z = 0 :=
    no_atom fun i he ↦ hd.ne' (by simpa [he] using (hx i).symm)
  have hs : Safe x z B := ⟨by simp [safe, hm], hfree⟩
  have hf : ¬ ∃ p ∈ domain z B, IsMaxOn (joint x) (domain z B) p := by
    rintro ⟨⟨a, b, δ, μ⟩, ⟨⟨hδ, hb⟩, hz, hc⟩, hmax⟩
    change μ = z at hz
    subst μ
    obtain ⟨a', s, hs', ha', hi⟩ :=
      NIGHeldConstants.equal_distance_improvement hn x hd hx hδ hb
    exact hi.not_ge (hmax (show (a', b, s, z) ∈ domain z B from ⟨⟨hs', ha'⟩, rfl, hc⟩))
  obtain ⟨u, L, h, hw⟩ := strict_escape hn (bounded hn hs) hf
  exact ⟨u, L, h, normal_of_equal hn hd hx hfree h.2.2.2.1 hw⟩

/-- On bounded data, every escaping maximizing sequence has a retained
subsequence. Nonattainment gives an actual strictly winning escape and
both the finite and retained suprema equal its value. -/
def Exhausts (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ) : Prop :=
  let D := domain z B
  (∀ u : ℕ → Param, (∀ᶠ k in atTop, u k ∈ D) → escapes D u →
    Tendsto (joint x ∘ u) atTop (𝓝 (sSup (joint x '' D))) →
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ Winner x z B (u ∘ φ) (sSup (joint x '' D))) ∧
  ((¬ ∃ p ∈ D, IsMaxOn (joint x) D p) ↔
    ∃ u L, StrictEscape x z B u L ∧ Winner x z B u L ∧ IsGreatest {v | Face x z B v} L)

theorem exhausts (hn : 0 < n) (hb : BddAbove (joint x '' domain z B)) : Exhausts x z B := by
  refine ⟨fun _ ↦ winning_subsequence hn hb, ?_, ?_⟩
  · intro hf
    obtain ⟨u, L, h, hw⟩ := strict_escape hn hb hf
    exact ⟨u, L, h, hw, hw.face, fun _ hv ↦
      face_le x z B (fun p hp ↦ (h.2.2.2.2.2 p hp).le) hv⟩
  · rintro ⟨u, L, h, _⟩ ⟨p, hp, hmax⟩
    exact (h.2.2.2.2.2 p hp).not_ge
      (le_of_tendsto h.2.2.1 (Eventually.of_forall fun k ↦ hmax (h.1 k)))

variable (x z)

/-- With tilt and location held, only a constrained normal or an eligible
half-mass collapse can win. Equal distances include a mismatched constant. -/
theorem beta_mu_failure (b : ℝ) (hn : 0 < n) :
    ((¬ BddAbove (joint x '' domain z (some b))) ↔ n < 2 * multiplicity x z) ∧
    (BddAbove (joint x '' domain z (some b)) → Exhausts x z (some b)) ∧
    (∀ d > 0, (∀ i, |x i - z| = d) →
      ∃ u L, StrictEscape x z (some b) u L ∧ Normal x z (some b) u L) :=
  ⟨beta_mu_unbounded_iff x z b hn, exhausts hn,
    fun _ hd hx ↦ equal_distance hn hd hx (by simp)⟩

/-- With location alone held, the retained list also includes IG on either
side and the one-third contact at an extreme. -/
theorem mu_failure (hn : 0 < n) :
    ((¬ BddAbove (joint x '' domain z none)) ↔
      (∃ c, ∀ i, x i = c) ∨ n < 2 * multiplicity x z ∨
        (extreme x z ∧ n < 3 * multiplicity x z)) ∧
    (BddAbove (joint x '' domain z none) → Exhausts x z none) ∧
    ((∃ i j, x i < x j) → ∀ d > 0, (∀ i, |x i - z| = d) →
      ∃ u L, StrictEscape x z none u L ∧ Normal x z none u L) :=
  ⟨mu_unbounded_iff x z hn, exhausts hn,
    fun hij _ hd hx ↦ equal_distance hn hd hx fun _ ↦ hij⟩

end
end UnivariateML.NIGHeldFailure
