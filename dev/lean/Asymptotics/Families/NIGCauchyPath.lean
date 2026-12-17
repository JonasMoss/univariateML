module

public import Asymptotics.Families.NIGCauchyMagnitude
public import UnivariateML.Family.NIGExponent
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Tactic

set_option linter.style.header false

/-! # The empirical radial penalty at Cauchy truth

A location and scale perturbation changes every normalized radius by
at most the sum of their absolute values divided by sample size. On an
exponential race path this error, like the unperturbed radii, is dominated
rank by rank by a path-dependent multiple of the limiting points. The
summable limiting cost at a larger argument then controls the whole row.

## Deviations

This is a pathwise assertion on good exponential paths. The signs may
vary arbitrarily between rows. No coupling of the regular scores is assumed.
-/

@[expose] public section
open Real Set Filter Topology
open UnivariateML.NIGExponent (q)

namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)
open BhattDepth (arrival arrival_pos)

private theorem radius_bounds (d m y : ℝ) :
    |y| - (|d| + |m|) ≤ q d (y-m) ∧ q d (y-m) ≤ |y| + (|d| + |m|) := by
  have hq : 0 ≤ q d (y-m) := sqrt_nonneg _
  have hs : q d (y-m)^2 = d^2 + (y-m)^2 := sq_sqrt (by positivity)
  have h1 : |y-m| ≤ q d (y-m) := by
    apply (sq_le_sq₀ (abs_nonneg _) hq).mp
    rw [sq_abs,hs]
    linarith [sq_nonneg d]
  have h2 : q d (y-m) ≤ |d| + |y-m| := by
    apply (sq_le_sq₀ hq (by positivity)).mp
    rw [hs, add_sq,sq_abs,sq_abs]
    linarith [mul_nonneg (abs_nonneg d) (abs_nonneg (y-m))]
  have h := abs_sub_abs_le_abs_sub y (y-m)
  rw [sub_sub_cancel] at h
  constructor <;> linarith [abs_nonneg d, abs_sub y m]

private theorem reciprocal_bound {x : ℕ → ℝ} (hx : x ∈ good) :
    ∃ C > 0, ∀ (n i : ℕ), i < n → 1 / (n : ℝ) ≤ C * points x i := by
  obtain ⟨A,hA,ha⟩ := BhattDepth.arrival_upper hx
  refine ⟨π * (A+1),by positivity,?_⟩
  intro n i hi
  have hn : 1 ≤ (n : ℝ) := by exact_mod_cast (show 1 ≤ n by omega)
  have hi' : (i : ℝ) < n := by exact_mod_cast hi
  have hp : 0 < (n : ℝ) := by linarith
  have h := arrival_pos hx i
  rw [points,abs_of_pos (by positivity)]
  field_simp
  nlinarith [ha i]

private theorem cost_mono : MonotoneOn cost (Ici 0) := by
  intro a ha b _ h
  rcases h.eq_or_lt with rfl | h
  · exact le_rfl
  · exact le_of_lt (sub_pos.mp (lt_of_le_of_lt
      (mul_nonneg (g_nonneg ha) (sub_nonneg.mpr h.le)) (cost_secant ha h).1))

variable {α : Type*} {l : Filter α} {N : α → ℕ} {x : ℕ → ℝ}
  {T D M : α → ℝ} {t : ℝ}

private noncomputable def rad (N : α → ℕ) (x : ℕ → ℝ) (b : α → ℕ → Bool)
    (D M : α → ℝ) (j : α) (i : ℕ) :=
  q (D j) (sign (b j i) * mag (N j) i x - M j) / (N j : ℝ)

private theorem rad_bounds (N : α → ℕ) (x : ℕ → ℝ) (b : α → ℕ → Bool)
    (D M : α → ℝ) (j : α) (i : ℕ) :
    |mag (N j) i x / N j| - (|D j| + |M j|) / N j ≤ rad N x b D M j i ∧
      rad N x b D M j i ≤ |mag (N j) i x / N j| + (|D j| + |M j|) / N j := by
  have h := radius_bounds (D j) (M j) (sign (b j i) * mag (N j) i x)
  rw [abs_mul,abs_sign,one_mul] at h
  rw [abs_div,abs_of_nonneg (show 0 ≤ (N j : ℝ) by positivity),← sub_div,← add_div]
  exact ⟨div_le_div_of_nonneg_right h.1 (Nat.cast_nonneg _),
    div_le_div_of_nonneg_right h.2 (Nat.cast_nonneg _)⟩

private theorem rad_limit (hx : x ∈ good) (hn : Tendsto N l atTop)
    (b : α → ℕ → Bool) (hd : Tendsto D l (𝓝 1)) (hm : Tendsto M l (𝓝 0)) (i : ℕ) :
    Tendsto (fun j ↦ rad N x b D M j i) l (𝓝 (points x i)) := by
  have h := ((magnitude_limit hx i).comp hn).abs
  rw [abs_of_pos ((sizes hx).pos i)] at h
  have hε := (hd.abs.add hm.abs).div_atTop (tendsto_natCast_atTop_atTop.comp hn)
  have h₁ := h.sub hε
  have h₂ := h.add hε
  rw [sub_zero] at h₁
  rw [add_zero] at h₂
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le h₁ h₂
    (fun j ↦ (rad_bounds N x b D M j i).1) (fun j ↦ (rad_bounds N x b D M j i).2)

private theorem rad_bound (hx : x ∈ good) (hn : Tendsto N l atTop)
    (b : α → ℕ → Bool) (hd : Tendsto D l (𝓝 1)) (hm : Tendsto M l (𝓝 0)) :
    ∃ C > 0, ∀ᶠ j in l, ∀ i < N j, rad N x b D M j i ≤ C * points x i := by
  obtain ⟨A,hA,ha⟩ := magnitude_bound hx
  obtain ⟨B,hB,hb⟩ := reciprocal_bound hx
  refine ⟨A+2*B,by positivity,?_⟩
  filter_upwards [hn.eventually ha,(hd.abs.add hm.abs).eventually
    (gt_mem_nhds (show |(1:ℝ)| + |(0:ℝ)| < 2 by norm_num))] with j hj he i hi
  apply (rad_bounds N x b D M j i).2.trans
  rw [add_mul,mul_assoc]
  apply add_le_add (hj i hi)
  calc
    _ ≤ 2 / (N j : ℝ) := div_le_div_of_nonneg_right he.le (Nat.cast_nonneg _)
    _ = 2 * (1 / (N j : ℝ)) := by ring
    _ ≤ _ := mul_le_mul_of_nonneg_left (hb _ _ hi) (by norm_num)

theorem penalty_limit_signs [l.NeBot] (hx : x ∈ good) (hn : Tendsto N l atTop)
    (b : α → ℕ → Bool) (hT : Tendsto T l (𝓝 t)) (ht : ∀ᶠ j in l, 0 ≤ T j)
    (hd : Tendsto D l (𝓝 1)) (hm : Tendsto M l (𝓝 0)) :
    Tendsto (fun j ↦ ∑ i : Fin (N j),
      cost (T j * q (D j) (obs (N j) (b j,x) i - M j) / (N j : ℝ)))
      l (𝓝 (penalty (points x) t)) := by
  obtain ⟨C,hC,hb⟩ := rad_bound hx hn b hd hm
  have ht0 := ge_of_tendsto hT ht
  let f (j : α) (i : ℕ) := if i < N j then cost (T j * rad N x b D M j i) else 0
  have hr (j : α) (i : ℕ) : 0 ≤ rad N x b D M j i :=
    div_nonneg (sqrt_nonneg _) (Nat.cast_nonneg _)
  have hf (i : ℕ) : Tendsto (fun j ↦ f j i) l (𝓝 (cost (t * points x i))) := by
    have h := hT.mul (rad_limit hx hn b hd hm i)
    have H := (cost_continuous _ (show t * points x i ∈ Ici 0 from
      mul_nonneg ht0 ((sizes hx).pos i).le)).tendsto.comp
        (tendsto_nhdsWithin_iff.mpr ⟨h, ht.mono fun j hj ↦ mul_nonneg hj (hr j i)⟩)
    apply H.congr'
    filter_upwards [hn.eventually (eventually_gt_atTop i)] with j hj
    simp [f,hj]
  have hs := penalty_summable (sizes hx) (show 0 ≤ (t+1)*C by positivity)
  have H := tendsto_tsum_of_dominated_convergence hs hf (by
    filter_upwards [ht,hb,hT.eventually (gt_mem_nhds (lt_add_one t))] with j hj hB hTj i
    have hR := mul_nonneg (show 0 ≤ (t+1)*C by positivity) ((sizes hx).pos i).le
    by_cases hi : i < N j
    · have hL := mul_nonneg hj (hr j i)
      rw [show f j i = _ from ite_eq_left hi,Real.norm_of_nonneg (cost_bound hL).1]
      apply cost_mono hL hR
      rw [mul_assoc]
      exact mul_le_mul hTj.le (hB i hi) (hr j i) (by positivity)
    · simpa [f,hi] using (cost_bound hR).1)
  apply H.congr
  intro j
  rw [tsum_eq_sum (s:=Finset.range (N j))]
  · simp only [obs,Finset.sum_fin_eq_sum_range]
    apply Finset.sum_congr rfl
    intro i hi
    simp [f,Finset.mem_range.mp hi,rad,mul_div_assoc]
  · intro i hi
    simp [f,show ¬i < N j from mt Finset.mem_range.mpr hi]

theorem penalty_limit [l.NeBot] {p : BhattRace.Path} (hx : p.2 ∈ good)
    (hn : Tendsto N l atTop) (hT : Tendsto T l (𝓝 t)) (ht : ∀ᶠ j in l, 0 ≤ T j)
    (hd : Tendsto D l (𝓝 1)) (hm : Tendsto M l (𝓝 0)) :
    Tendsto (fun j ↦ ∑ i : Fin (N j),
      cost (T j * q (D j) (obs (N j) p i - M j) / (N j : ℝ)))
      l (𝓝 (penalty (points p.2) t)) :=
  penalty_limit_signs hx hn (fun _ ↦ p.1) hT ht hd hm

end Asymptotics.NIGCauchy
