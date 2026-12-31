module

public import UnivariateML.Family.GandhTailBounds

/-!
# Compact upper level sets for free Tukey g-and-h tails

A separated observation controls the free exponent. If the scale is
bounded below or the median is separated from every observation, each
score has a common upper bound. Together these facts give compact
upper level sets of the exact finite-sample likelihood.

## Deviations

The skew is held. The compactness argument requires a positive lower
bound for the distance of at least one observation from the median.
Constant samples without this separation are treated separately.
-/

@[expose] public section

namespace UnivariateML.GandhTail

open Real GQuantile Gandh Set

noncomputable section

variable {n : ℕ} {μ σ g t d c : ℝ} {x : Fin n → ℝ} {H : Set (ℝ × ℝ)}

abbrev Point (n : ℕ) := (ℝ × ℝ) × ℝ × (Fin n → ℝ)

def graph (x : Fin n → ℝ) (H : Set (ℝ × ℝ)) (g : ℝ) : Set (Point n) :=
  {p | p.1 ∈ H ∧ 0 ≤ p.1.2 ∧ 0 ≤ p.2.1 ∧
    ∀ i, forward (shape g) p.1.1 p.1.2 p.2.1 (p.2.2 i) = x i}

def total (g : ℝ) (p : Point n) :=
  ∑ i, score (shape g) p.1.2 p.2.1 (p.2.2 i)

structure Separated (x : Fin n → ℝ) (H : Set (ℝ × ℝ)) (d c : ℝ) : Prop where
  distance : 0 < d
  floor : 0 < c
  witness : ∀ μ σ, (μ, σ) ∈ H → ∃ i, d ≤ |x i - μ|
  cover : ∀ μ σ, (μ, σ) ∈ H → c ≤ σ ∨ ∀ i, d ≤ |x i - μ|

theorem closed_graph (x : Fin n → ℝ) (hH : IsClosed H) (g : ℝ) :
    IsClosed (graph x H g) := by
  have hc (i : Fin n) : Continuous (fun p : Point n ↦
      forward (shape g) p.1.1 p.1.2 p.2.1 (p.2.2 i)) := by
    have hl := (regular g).contL
    have hb := (regular g).contB
    unfold forward
    fun_prop
  unfold graph
  have hH' : IsClosed {p : Point n | p.1 ∈ H} := hH.preimage continuous_fst
  have hs : IsClosed {p : Point n | 0 ≤ p.1.2} := isClosed_le continuous_const (by fun_prop)
  have hk : IsClosed {p : Point n | 0 ≤ p.2.1} := isClosed_le continuous_const (by fun_prop)
  have he : IsClosed {p : Point n |
      ∀ i, forward (shape g) p.1.1 p.1.2 p.2.1 (p.2.2 i) = x i} := by
    rw [ofPred_forall]
    exact isClosed_iInter fun i ↦ isClosed_eq (hc i) continuous_const
  exact hH'.inter (hs.inter (hk.inter he))

namespace Separated

variable (h : Separated x H d c)

include h

theorem positive {p : Point n} (hp : p ∈ graph x H g) : 0 < p.1.2 := by
  obtain ⟨i, hi⟩ := h.witness _ _ hp.1
  refine lt_of_le_of_ne hp.2.1 (fun he ↦ ?_)
  have hh := hp.2.2.2 i
  rw [forward, ← he, zero_mul, zero_mul, add_zero] at hh
  rw [← hh, sub_self, abs_zero] at hi
  exact h.distance.not_ge hi

theorem continuous_total (g : ℝ) : ContinuousOn (total g) (graph x H g) := by
  apply continuousOn_finsetSum
  intro i _
  unfold score
  apply ContinuousOn.sub (by fun_prop)
  apply ContinuousOn.log
  · have hd := (regular g).contD
    have hl := (regular g).contL
    have hp := (regular g).contP
    have hb := (regular g).contB
    unfold jac
    fun_prop
  · exact fun p hp ↦ ((regular g).positive (h.positive hp) hp.2.2.1 _).ne'

/-- Coercivity constants may depend on the fixed skew. -/
theorem level_bounds (g b : ℝ) :
    ∃ R K : ℝ, ∀ p ∈ graph x H g, b ≤ total g p →
      |p.1.1| ≤ R ∧ p.1.2 ≤ R ∧ p.2.1 ≤ K ∧ ∀ i, |p.2.2 i| ≤ R := by
  let B := max (-log c + (|g|+1)^2/2) (-log d + (2*|g|+2)^2/2)
  let a := b - n * B + B
  let J := exp (-a)
  let R := |B| + |a| + 1
  let X := ∑ i, |x i|
  let U := R + exp (|g| * R) * J + X + exp (2*|g| * R) * J * R
  let K := exp (2*|g| * R) * J^2 / d^2
  have hJ : 0 < J := exp_pos _
  have hR : 0 < R := by unfold R; positivity
  have hX : 0 ≤ X := Finset.sum_nonneg fun _ _ ↦ abs_nonneg _
  have hB : 0 ≤ |B| := abs_nonneg _
  refine ⟨U, K, ?_⟩
  rintro ⟨⟨μ, σ⟩, t, z⟩ hp hb
  have hs : 0 < σ := h.positive hp
  have hk : 0 ≤ t := hp.2.2.1
  have hx (i : Fin n) : forward (shape g) μ σ t (z i) = x i := hp.2.2.2 i
  let f (i : Fin n) := score (shape g) σ t (z i)
  have hf (i : Fin n) : f i ≤ B - |z i| := by
    rcases h.cover μ σ hp.1 with hc|hd
    · exact (score_scale hs hk h.floor hc g _).trans (sub_le_sub (le_max_left _ _) le_rfl)
    · exact (score_separated hs hk (hx i) h.distance (hd i)).trans
        (sub_le_sub (le_max_right _ _) le_rfl)
  have hsum : ∑ i, (B - f i) ≤ n * B - b := by
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    exact sub_le_sub_left hb _
  have hl (i : Fin n) : B - f i ≤ n * B - b :=
    (Finset.single_le_sum (f := fun j ↦ B - f j)
      (fun j _ ↦ by linarith [hf j, abs_nonneg (z j)]) (Finset.mem_univ i)).trans hsum
  have hz (i : Fin n) : |z i| ≤ R := by
    unfold R a
    linarith [hf i, hl i, neg_le_abs (b-n*B+B), le_abs_self B]
  obtain ⟨i, hd⟩ := h.witness μ σ hp.1
  have hj : jac (shape g) σ t (z i) ≤ J := by
    apply jac_ceiling hs hk
    change b - n * B + B ≤ f i
    linarith [hl i]
  have hpos := (regular g).positive hs hk (z i)
  have hσ : σ ≤ exp (|g| * R) * J := by
    refine (scale_bound g (z i) hs hk).trans ?_
    gcongr
    exact hz i
  have hμ : |μ| ≤ X + exp (2*|g| * R) * J * R := by
    have hi : |x i| ≤ X := Finset.single_le_sum
      (f := fun j ↦ |x j|) (fun _ _ ↦ abs_nonneg _) (Finset.mem_univ i)
    have hOff : |x i - μ| ≤ exp (2*|g| * R) * J * R := by
      refine (offset_bound hs hk (hx i)).trans ?_
      gcongr <;> exact hz i
    linarith [abs_sub (x i) (x i - μ), show |x i - (x i - μ)| = |μ| by rw [sub_sub_cancel]]
  have hK : t ≤ K := by
    unfold K
    rw [le_div_iff₀ (pow_pos h.distance 2)]
    refine (tail_bound hs hk (hx i) h.distance hd).trans ?_
    gcongr
    exact hz i
  have hJR := mul_pos (mul_pos (exp_pos (2*|g| * R)) hJ) hR
  have hJ' := mul_pos (exp_pos (|g| * R)) hJ
  exact ⟨hμ.trans (by unfold U; linarith), hσ.trans (by unfold U; linarith), hK,
    fun j ↦ (hz j).trans (by unfold U; linarith)⟩


theorem compact_level (hH : IsClosed H) (g b : ℝ) :
    IsCompact (graph x H g ∩ {p | b ≤ total g p}) := by
  obtain ⟨R, K, hb⟩ := h.level_bounds g b
  let lo : Point n := ((-R, 0), 0, fun _ ↦ -R)
  let hi : Point n := ((R, R), K, fun _ ↦ R)
  have hcl := (closed_graph x hH g).isClosed_le (continuousOn_const (c := b))
    (h.continuous_total g)
  apply (isCompact_Icc (a := lo) (b := hi)).of_isClosed_subset hcl
  rintro p ⟨hp, hp'⟩
  obtain ⟨hμ, hσ, hk, hz⟩ := hb p hp hp'
  exact ⟨⟨⟨(abs_le.mp hμ).1, hp.2.1⟩, hp.2.2.1, fun j ↦ (abs_le.mp (hz j)).1⟩,
    ⟨(abs_le.mp hμ).2, hσ⟩, hk, fun j ↦ (abs_le.mp (hz j)).2⟩

theorem exists_max (hH : IsClosed H) (g : ℝ) (hfeas : ∃ μ σ, (μ, σ) ∈ H ∧ 0 < σ) :
    ∃ v, IsGreatest (values shape x fun μ σ a _ ↦ (μ, σ) ∈ H ∧ a = g) v := by
  obtain ⟨μ, σ, hH', hs⟩ := hfeas
  choose z hz using fun i ↦ inverse_exists (x i) μ g hs one_pos
  let p : Point n := ((μ, σ), 1, z)
  have hp : p ∈ graph x H g := ⟨hH', hs.le, zero_le_one, hz⟩
  obtain ⟨q, hq, hmax⟩ := (h.compact_level hH g (total g p)).exists_isMaxOn
    ⟨p, hp, le_refl (total g p)⟩ ((h.continuous_total g).mono inter_subset_left)
  have hq' := h.positive hq.1
  refine ⟨total g q, ⟨q.1.1, q.1.2, g, q.2.1, q.2.2, ⟨hq.1.1, rfl⟩, hq', hq.1.2.2.1,
    hq.1.2.2.2, fun _ ↦ (regular g).positive hq' hq.1.2.2.1 _, rfl⟩, ?_⟩
  rintro _ ⟨u, s, a, t, y, ⟨hh, ha⟩, hs, hk, hy, _, rfl⟩
  subst a
  let r : Point n := ((u, s), t, y)
  have hr : r ∈ graph x H g := ⟨hh, hs.le, hk, hy⟩
  change total g r ≤ total g q
  rcases le_total (total g p) (total g r) with hl|hl
  · exact hmax ⟨hr, hl⟩
  · exact hl.trans hq.2

end Separated

end
end UnivariateML.GandhTail
end
