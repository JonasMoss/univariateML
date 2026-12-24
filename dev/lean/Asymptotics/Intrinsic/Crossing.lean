module

public import Asymptotics.Intrinsic.Separable
public import Mathlib.Data.Finset.Sort
public import Mathlib.Topology.Order.IntermediateValue

set_option linter.style.header false

/-!
# Bounded crossings on a linearly ordered observation space

## Deviations

Alternation counts strict comparisons of actual versions, ignoring ties.
The interval criterion requires a uniform bound for every ordered pair.
The Gaussian specialization keeps the geometric, measurability and fit
hypotheses of the intrinsic VC theorem.
-/

@[expose] public section
open Finset MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic

variable {X ι : Type*} [LinearOrder X] {g : ι → X → ℝ} {D K : ℕ}

/-- Bound the length of a strictly alternating subsequence of comparisons.
The first function wins at even indices, the second at odd indices. -/
def AlternationBound (g : ι → X → ℝ) (D : ℕ) : Prop :=
  ∀ t w : ι, ∀ {n : ℕ} (x : Fin n → X), StrictMono x →
    (∀ i, if i.val % 2 = 0 then g w (x i) < g t (x i) else g t (x i) < g w (x i)) →
    n ≤ D

/-- The strict comparison set is a union of at most K intervals.
Empty pieces and singletons are allowed. -/
def ComparisonIntervals (g : ι → X → ℝ) (K : ℕ) : Prop :=
  ∀ t w : ι, ∃ I : Fin K → Set X, (∀ j, Set.OrdConnected (I j)) ∧
    ∀ x, g w x < g t x ↔ ∃ j, x ∈ I j

theorem AlternationBound.vc (h : AlternationBound g D) : VCSubgraph g D := by
  classical
  intro α _ x u hs
  have hinj : Function.Injective x := by
    intro i j he
    by_contra hij
    obtain ⟨t, ht⟩ := hs {i}
    obtain ⟨w, hw⟩ := hs {j}
    have h1 := (ht i).mp (by simp)
    have h2 := le_of_not_gt (mt (ht j).mpr (by simp [Ne.symm hij]))
    have h3 := (hw j).mp (by simp)
    have h4 := le_of_not_gt (mt (hw i).mpr (by simp [hij]))
    rw [he] at h1 h4
    exact (lt_irrefl _) (((h1.trans_le h2).trans h3).trans_le h4)
  let s := univ.image x
  have hcard : s.card = Fintype.card α := (card_image_of_injective _ hinj).trans card_univ
  let e := s.orderEmbOfFin hcard
  have he (i) : ∃ j, x j = e i := by
    obtain ⟨j, _, hj⟩ := mem_image.mp (s.orderEmbOfFin_mem hcard i)
    exact ⟨j, hj⟩
  choose a ha using he
  have hai : Function.Injective a := fun i j hij ↦
    e.injective ((ha i).symm.trans ((congrArg x hij).trans (ha j)))
  let S := (univ.filter fun i : Fin (Fintype.card α) ↦ i.val % 2 = 0).image a
  obtain ⟨t, ht⟩ := hs S
  obtain ⟨w, hw⟩ := hs (univ \ S)
  apply h t w e e.strictMono
  intro i
  have hmem : a i ∈ S ↔ i.val % 2 = 0 := by simp [S, hai.eq_iff]
  rw [← ha i]
  split
  next hi =>
    have hyes := (ht _).mp (hmem.mpr hi)
    have hno := mt (hw (a i)).mpr (by simp [hmem, hi])
    exact (le_of_not_gt hno).trans_lt hyes
  next hi =>
    have hyes := (hw (a i)).mp (by simp [hmem, hi])
    exact (le_of_not_gt (mt (ht _).mpr (mt hmem.mp hi))).trans_lt hyes

theorem ComparisonIntervals.alternation (h : ComparisonIntervals g K) :
    AlternationBound g (2 * K) := by
  intro t w n x hx hwin
  by_contra! hn
  obtain ⟨I, hi, he⟩ := h t w
  let even (i : Fin (K+1)) : Fin n := ⟨2*i.val, by omega⟩
  have hw (i) : ∃ j, x (even i) ∈ I j := by
    apply (he _).mp
    simpa [even] using hwin (even i)
  choose c hc using hw
  have hdiff (i j : Fin (K+1)) (hij : i < j) : c i ≠ c j := by
    intro hsame
    let k : Fin n := ⟨2*i.val + 1, by omega⟩
    have hl : even i < k := by change 2*i.val < 2*i.val + 1; omega
    have hr : k < even j := by change 2*i.val + 1 < 2*j.val; omega
    have hm := (hi (c j)).out (hsame ▸ hc i) (hc j) ⟨(hx hl).le, (hx hr).le⟩
    have hlt := (he (x k)).mpr ⟨_, hm⟩
    have hodd : k.val % 2 ≠ 0 := by change (2*i.val + 1) % 2 ≠ 0; omega
    exact (not_lt.mpr hlt.le) (by simpa [hodd] using hwin k)
  have hinj : Function.Injective c := by
    intro i j heq
    exact le_antisymm (le_of_not_gt fun hji ↦ hdiff j i hji heq.symm)
      (le_of_not_gt fun hij ↦ hdiff i j hij heq)
  simpa using Fintype.card_le_of_injective c hinj

theorem ComparisonIntervals.vc (h : ComparisonIntervals g K) : VCSubgraph g (2*K) :=
  h.alternation.vc

/-- A monotone transformation can lose strict comparisons but cannot reverse them. -/
theorem AlternationBound.transform (h : AlternationBound g D)
    (f : ℝ → ℝ) (hf : Monotone f) :
    AlternationBound (fun t x ↦ f (g t x)) D := by
  intro t w n x hx hw
  apply h t w x hx
  intro i
  specialize hw i
  split at hw <;> rename_i hi <;> simp only [hi, ↓reduceIte] <;> exact hf.reflect_lt hw

/-- A pair can be identical. Otherwise it admits a continuous sign witness
on an interval containing all strict comparisons. Only the zeros of this
witness inside the interval count. -/
def ComparisonRoots (g : ι → ℝ → ℝ) (K : ℕ) : Prop :=
  ∀ t w : ι, g t = g w ∨
    ∃ (U : Set ℝ) (f : ℝ → ℝ) (Z : Finset ℝ), Set.OrdConnected U ∧
      ContinuousOn f U ∧ Z.card ≤ K ∧ (∀ x ∈ U, f x = 0 → x ∈ Z) ∧
      (∀ x, g w x < g t x → x ∈ U ∧ 0 < f x) ∧
      (∀ x, g t x < g w x → x ∈ U ∧ f x < 0)

theorem ComparisonRoots.alternation {v : ι → ℝ → ℝ} (h : ComparisonRoots v K) :
    AlternationBound v (K+1) := by
  intro t w n x hx hw
  cases n with
  | zero => omega
  | succ n =>
    rcases h t w with heq|⟨U, f, Z, hu, hf, hk, hz, hp, hm⟩
    · have hh := hw 0
      simp [heq] at hh
    have hsign (i : Fin (n+1)) : x i ∈ U ∧
        (if i.val % 2 = 0 then 0 < f (x i) else f (x i) < 0) := by
      specialize hw i
      split at hw
      next he => simpa only [he, ↓reduceIte] using hp _ hw
      next he => simpa only [he, ↓reduceIte] using hm _ hw
    have hex (i : Fin n) : ∃ z ∈ Z, z ∈ Set.Ioo (x i.castSucc) (x i.succ) := by
      have ha := (hsign i.castSucc).2
      have hb := (hsign i.succ).2
      have hle := (hx (show i.castSucc < i.succ from Fin.castSucc_lt_succ)).le
      have hsub := hu.out (hsign i.castSucc).1 (hsign i.succ).1
      have hh : (0 : ℝ) ∈ f '' Set.Ioo (x i.castSucc) (x i.succ) := by
        simp only [Fin.val_castSucc, Fin.val_succ] at ha hb
        split at ha <;> split at hb
        · omega
        · exact intermediate_value_Ioo' hle (hf.mono hsub) ⟨hb, ha⟩
        · exact intermediate_value_Ioo hle (hf.mono hsub) ⟨ha, hb⟩
        · omega
      obtain ⟨z, hmem, he⟩ := hh
      exact ⟨z, hz z (hsub (Set.Ioo_subset_Icc_self hmem)) he, hmem⟩
    choose z hmem hbetween using hex
    have hmono : StrictMono z := by
      intro i j hij
      have hij' : i.succ ≤ j.castSucc := by
        change i.val + 1 ≤ j.val
        omega
      exact ((hbetween i).2.trans_le (hx.monotone hij')).trans (hbetween j).1
    have hc := card_le_card (show univ.image z ⊆ Z by
      intro y hy
      obtain ⟨i, _, rfl⟩ := mem_image.mp hy
      exact hmem i)
    rw [card_image_of_injective _ hmono.injective, card_univ, Fintype.card_fin] at hc
    omega

theorem ComparisonRoots.vc {v : ι → ℝ → ℝ} (h : ComparisonRoots v K) :
    VCSubgraph v (K+1) := h.alternation.vc

/-- Sharpness on a finite chain. Each pair of consecutive points contributes
at most one interval to any strict comparison, yet every labelling occurs. -/
theorem comparison_sharp (K : ℕ) :
    ∃ v : Finset (Fin (2*K)) → Fin (2*K) → ℝ, ComparisonIntervals v K ∧
      ∀ D, VCSubgraph v D → 2*K ≤ D := by
  let v (s : Finset (Fin (2*K))) (x : Fin (2*K)) : ℝ := if x ∈ s then 1 else 0
  refine ⟨v, ?_, ?_⟩
  · intro t w
    let I (j : Fin K) := {x : Fin (2*K) | x.val / 2 = j.val ∧ v w x < v t x}
    refine ⟨I, fun j ↦ ⟨?_⟩, fun x ↦ ?_⟩
    · intro x hx y hy z hz
      have ha := hx.1
      have hb := hy.1
      have h1 : x.val ≤ z.val := hz.1
      have h2 : z.val ≤ y.val := hz.2
      rcases (show z = x ∨ z = y by omega) with rfl|rfl
      · exact hx
      · exact hy
    · exact ⟨fun h ↦ ⟨⟨x.val / 2, by omega⟩, rfl, h⟩, fun ⟨_, hj⟩ ↦ hj.2⟩
  · intro D h
    have hh := h (id : Fin (2*K) → Fin (2*K)) (fun _ ↦ 0) (fun S ↦
      ⟨S, fun i ↦ by by_cases hi : i ∈ S <;> simp [v, hi]⟩)
    simpa using hh

variable [MeasurableSpace X] {μ ν : Measure X} {p : X → ℝ} {Q : Set (X → ℝ)}

/-- Uniformity is needed only on one fixed Hellinger ball. -/
def LocalCrossing (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ)) : Prop :=
  ∃ ρ : ℝ, 0 < ρ ∧ ∃ D : ℕ,
    AlternationBound (fun q : {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2} ↦ q.val) D

theorem LocalCrossing.of_intervals {ρ : ℝ} (hr : 0 < ρ)
    (h : ComparisonIntervals (fun q : {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2} ↦ q.val) K) :
    LocalCrossing μ p Q := ⟨ρ, hr, 2*K, h.alternation⟩

theorem LocalCrossing.of_roots {μ₀ : Measure ℝ} {p₀ : ℝ → ℝ} {Q₀ : Set (ℝ → ℝ)}
    {ρ : ℝ} (hr : 0 < ρ)
    (h : ComparisonRoots (fun q : {q ∈ Q₀ | hellingerSq μ₀ p₀ q ≤ ρ ^ 2} ↦ q.val) K) :
    LocalCrossing μ₀ p₀ Q₀ := ⟨ρ, hr, K+1, h.alternation⟩

/-- A covering parametrization suffices. The representation may be nonunique. -/
theorem LocalCrossing.of_coverage {ρ : ℝ} (hr : 0 < ρ) (h : AlternationBound g D)
    (hcover : ∀ q ∈ Q, hellingerSq μ p q ≤ ρ ^ 2 → ∃ t, q = g t) :
    LocalCrossing μ p Q := by
  refine ⟨ρ, hr, D, ?_⟩
  intro t w n x hx hw
  obtain ⟨i, hi⟩ := hcover t.val t.property.1 t.property.2
  obtain ⟨j, hj⟩ := hcover w.val w.property.1 w.property.2
  exact h i j x hx (by simpa only [hi, hj] using hw)

theorem LocalCrossing.vc (h : LocalCrossing μ p Q) : LocalVC μ p Q := by
  obtain ⟨ρ, hr, D, ha⟩ := h
  exact ⟨ρ, hr, D, (ha.transform Real.sqrt (fun _ _ hle ↦ Real.sqrt_le_sqrt hle)).vc⟩

variable {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin d)

/-- The intrinsic Gaussian limit from ordered comparisons on a single ball. -/
theorem FlatModel.gaussian_of_crossing [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalCrossing μ p Q) (hd : LocalDense μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  exact H.gaussian_of_vc_dense S hp J hc hreach hj ha h.vc hd hcons hf hm

end Asymptotics.Intrinsic
end
