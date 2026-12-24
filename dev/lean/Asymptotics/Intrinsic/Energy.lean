module

public import Asymptotics.Intrinsic.Tangent
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# An intrinsic maximal inequality for short traversals

## Deviations

The envelope is determined by a countable set of trials with a common
exceptional null set. Each finite subset needs a short traversal.
-/

@[expose] public section
open MeasureTheory Finset RealInnerProductSpace Filter Topology
open scoped ENNReal
namespace Asymptotics.Intrinsic
variable {X ι : Type*} [MeasurableSpace X] {μ : Measure X}
local notation "L" => Lp ℝ 2 μ

theorem abs_product (f g : L) :
    (∫ x, |f x| * |g x| ∂μ) ≤ ‖f‖ * ‖g‖ := by
  have h := abs_real_inner_le_norm |g| |f|
  rw [norm_abs_eq_norm, norm_abs_eq_norm, mul_comm] at h
  refine le_trans (le_of_eq ?_) ((le_abs_self _).trans h)
  rw [L2.inner_def]
  apply integral_congr_ae
  filter_upwards [Lp.coeFn_abs f, Lp.coeFn_abs g] with x hx hy
  simp [hx, hy]

theorem square_step (f g : L) :
    (∫ x, |f x ^ 2 - g x ^ 2| ∂μ) ≤ ‖f - g‖ * (‖f‖ + ‖g‖) := by
  refine le_trans ?_ ((abs_product (f-g) (f+g)).trans
    (mul_le_mul_of_nonneg_left (norm_add_le f g) (norm_nonneg _)))
  apply le_of_eq
  apply integral_congr_ae
  filter_upwards [Lp.coeFn_sub f g, Lp.coeFn_add f g] with x hx hy
  simp only [hx, hy, Pi.sub_apply, Pi.add_apply, ← abs_mul]
  congr 1
  ring

/-- A finite path majorizes every visited square, regardless of order. -/
theorem path_bound (f : ℕ → L) (n : ℕ) {a : ℝ} (ha : ∀ i, ‖f i‖ ≤ a) :
    ∃ B : X → ℝ, Integrable B μ ∧ (∀ x, 0 ≤ B x) ∧
      (∫ x, B x ∂μ) ≤ a ^ 2 + 2 * a * ∑ i ∈ range n, ‖f (i+1) - f i‖ ∧
      ∀ x, ∀ i ≤ n, f i x ^ 2 ≤ B x := by
  induction n with
  | zero =>
    refine ⟨_, (Lp.memLp (f 0)).integrable_sq, fun x ↦ sq_nonneg _, ?_, ?_⟩
    · simpa [norm_sq_integral] using pow_le_pow_left₀ (norm_nonneg _) (ha 0) 2
    · simp
  | succ n ih =>
    obtain ⟨B, hi, hb, he, hall⟩ := ih
    have hj : Integrable (fun x ↦ |f (n+1) x ^ 2 - f n x ^ 2|) μ :=
       ((Lp.memLp (f (n+1))).integrable_sq.sub (Lp.memLp (f n)).integrable_sq).abs
    refine ⟨fun x ↦ B x + |f (n+1) x ^ 2 - f n x ^ 2|, hi.add hj,
      fun x ↦ add_nonneg (hb x) (abs_nonneg _), ?_, ?_⟩
    · rw [integral_add hi hj, sum_range_succ]
      have hs := (square_step (f (n+1)) (f n)).trans
        (mul_le_mul_of_nonneg_left (add_le_add (ha _) (ha _)) (norm_nonneg _))
      linarith
    intro x i h
    rcases Nat.eq_or_lt_of_le h with rfl|hlt
    · linarith [hall x n le_rfl, le_abs_self (f (n+1) x ^ 2 - f n x ^ 2)]
    exact (hall x i (Nat.le_of_lt_succ hlt)).trans (le_add_of_nonneg_right (abs_nonneg _))
/-- The visited sequence can be reordered separately for every finite set. -/
def ShortPaths (u : ℕ → L) (b : ℝ) : Prop :=
  ∀ s : Finset ℕ, ∃ (f : ℕ → ℕ) (m : ℕ), (∀ j ∈ s, ∃ i ≤ m, f i = j) ∧
    (∑ i ∈ range m, ‖u (f (i+1)) - u (f i)‖) ≤ b

theorem ShortPaths.maximal {u : ℕ → L} {a b : ℝ} (h : ShortPaths u b)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hu : ∀ i, ‖u i‖ ≤ a) :
    ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) μ ∧
      (∫ x, B x ^ 2 ∂μ) ≤ a ^ 2 + 2 * a * b ∧ ∀ᵐ x ∂μ, ∀ i, |u i x| ≤ B x := by
  let F (s : Finset ℕ) (x : X) := ⨆ i : ↥s, ENNReal.ofReal (u i.val x ^ 2)
  have hm (s) : Measurable (F s) :=
    Measurable.iSup fun i ↦
      ((Lp.stronglyMeasurable (u i.val)).measurable.pow_const 2).ennreal_ofReal
  have hd : Directed (· ≤ ·) F := by
    have hmono : Monotone F := by
      intro s t hst x
      exact iSup_le fun i ↦ le_iSup (fun j : ↥t ↦ ENNReal.ofReal (u j.val x ^ 2))
        ⟨i.val, hst i.property⟩
    exact hmono.directed_le
  let G := fun x ↦ ⨆ s, F s x
  have hg : Measurable G := Measurable.iSup hm
  have hle : (∫⁻ x, G x ∂μ) ≤ ENNReal.ofReal (a ^ 2 + 2 * a * b) := by
    unfold G
    rw [lintegral_iSup_directed (fun s ↦ (hm s).aemeasurable) hd]
    apply iSup_le
    intro s
    obtain ⟨f,m,hvisit,hlen⟩ := h s
    obtain ⟨B, hi, hp, he, hdom⟩ := path_bound (u ∘ f) m (fun i ↦ hu _)
    have hB : (∫ x, B x ∂μ) ≤ a ^ 2 + 2 * a * b :=
      he.trans (by gcongr; exact hlen)
    refine le_trans ?_ (ENNReal.ofReal_le_ofReal hB)
    rw [ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ hp)]
    apply lintegral_mono
    intro x
    apply iSup_le
    intro j
    obtain ⟨i,him,heq⟩ := hvisit j.val j.property
    exact ENNReal.ofReal_le_ofReal (by rw [← heq]; exact hdom x i him)
  have ht := hle.trans_lt ENNReal.ofReal_lt_top
  have hfin := ae_lt_top hg ht.ne
  refine ⟨fun x ↦ Real.sqrt (G x).toReal, ?_, ?_, ?_⟩
  · simp_rw [Real.sq_sqrt ENNReal.toReal_nonneg]
    exact integrable_toReal_of_lintegral_ne_top hg.aemeasurable ht.ne
  · simp_rw [Real.sq_sqrt ENNReal.toReal_nonneg]
    rw [integral_toReal hg.aemeasurable hfin]
    exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hle).trans
      (ENNReal.toReal_ofReal (by positivity)).le
  filter_upwards [hfin] with x hx
  intro i
  have hh : ENNReal.ofReal (u i x ^ 2) ≤ G x :=
    le_trans (le_iSup (fun j : ↥({i} : Finset ℕ) ↦ ENNReal.ofReal (u j.val x ^ 2))
      ⟨i, by simp⟩) (le_iSup (fun s ↦ F s x) {i})
  have hh' := ENNReal.toReal_mono hx.ne hh
  rw [ENNReal.toReal_ofReal (sq_nonneg _)] at hh'
  exact (Real.sqrt_sq_eq_abs _).symm.le.trans (Real.sqrt_le_sqrt hh')

variable {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]

/-- The unscaled normal component, as an L² element. -/
noncomputable def normalPart (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection]
    (z : Lp ℝ 2 μ) := z - T.starProjection z

theorem ShortPaths.normal {u : ℕ → L} {b : ℝ} (h : ShortPaths u b)
    (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection] :
    ShortPaths (fun i ↦ normalPart T (u i)) b := by
  intro s
  obtain ⟨f,m,hf,he⟩ := h s
  refine ⟨f,m,hf, (sum_le_sum ?_).trans he⟩
  intro i _
  have hh := T.norm_sq_eq_add_norm_sq_starProjection (u (f (i+1)) - u (f i))
  rw [T.starProjection_orthogonal_val] at hh
  have eq : normalPart T (u (f (i+1))) - normalPart T (u (f i)) =
      normalPart T (u (f (i+1)) - u (f i)) := by
    unfold normalPart
    rw [map_sub]
    abel
  rw [eq]
  apply le_of_sq_le_sq _ (norm_nonneg _)
  unfold normalPart
  linarith [sq_nonneg ‖T.starProjection (u (f (i+1)) - u (f i))‖]

/-- Individual normal energies are uniformly little-o of the squared radius.
The supremum in this condition is outside the integral. -/
def NormalSmall (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection] : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ‖normalPart T (chord μ p q)‖ ^ 2 ≤ ε * r ^ 2

/-- Each small ball admits countably many envelope-determining trials.
The traversal cost uses the doubled root chord, twice Hellinger distance. -/
def ShortSelector (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) : Prop :=
  ∃ C δ : ℝ, 0 ≤ C ∧ 0 < δ ∧ ∀ r : ℝ, 0 < r → r ≤ δ →
    ∃ u : ℕ → X → ℝ, (∀ i, u i ∈ Q ∧ hellingerSq μ p (u i) ≤ r ^ 2) ∧
      ShortPaths (fun i ↦ chord μ p (u i)) (C * r) ∧
      ∀ᵐ x ∂μ, ∀ b : ℝ, (∀ i, |residual p (u i) (v (u i)) x| ≤ b) →
        ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 → |residual p q (v q) x| ≤ b

theorem ShortSelector.uniformFlat (h : ShortSelector μ p Q v)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q)
    (hs : NormalSmall μ p Q T) : UniformFlat μ p Q v := by
  obtain ⟨C, δ, hC, hδ, hsel⟩ := h
  intro ε hε
  let t := min 1 (ε / (1 + 2*C))
  have ht : 0 < t := by unfold t; positivity
  have ht' : t ^ 2 + 2 * t * C ≤ ε := by
    have h1 : t ≤ 1 := min_le_left _ _
    have h2 : t * (1 + 2*C) ≤ ε := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    nlinarith
  obtain ⟨ρ, hρ, hsmall⟩ := hs (t ^ 2) (by positivity)
  refine ⟨min ρ δ, lt_min hρ hδ, fun r hr hr' ↦ ?_⟩
  obtain ⟨u, hu, hpath, hdom⟩ := hsel r hr (le_min_iff.mp hr').2
  let z (i : ℕ) := normalPart T (chord μ p (u i))
  have hbound (i) : ‖z i‖ ≤ t * r := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow]
    exact hsmall r hr (le_min_iff.mp hr').1 _ (hu i).1 (hu i).2
  obtain ⟨B, hi, he, hall⟩ := (hpath.normal T).maximal
    (by positivity : 0 ≤ t*r) (by positivity) hbound
  refine ⟨B, hi, he.trans ?_, ?_⟩
  · exact le_trans (le_of_eq (by ring)) (mul_le_mul_of_nonneg_right ht' (sq_nonneg r))
  have hz (i) : ⇑(z i) =ᵐ[μ] residual p (u i) (v (u i)) := by
    obtain ⟨hi', hn'⟩ := hq _ (hu i).1
    filter_upwards [Lp.coeFn_sub (chord μ p (u i)) (T.starProjection (chord μ p (u i))),
      chord_ae hp hn hi' hn', hv _ (hu i).1] with x hx hx' hx''
    simp only [z, normalPart, hx, Pi.sub_apply, hx', hx'', residual]
  filter_upwards [hall, hdom, ae_all_iff.mpr hz] with x hx hd heq
  exact hd _ fun i ↦ by rw [← heq i]; exact hx i

theorem ShortSelector.iff_normalSmall (h : ShortSelector μ p Q v)
    (hp : Integrable p μ) (hn : ∀ x, 0 ≤ p x)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] v q) :
    UniformFlat μ p Q v ↔ NormalSmall μ p Q T :=
  ⟨fun hf _ he ↦ hf.tangent_error T hp hn hq hv he, h.uniformFlat hp hn hq hv⟩

end Asymptotics.Intrinsic
end
