module

public import Asymptotics.Families.GedWinner

set_option linter.style.header false

/-! # Compactness of competitive GED smoothing parameters

An affine envelope on each side's arrivals gives a geometric series
below the exponential penalty. Two supporting lines then bound the
width and the endpoint displacements of every competitive trial. A
single contact mark rules out all sufficiently small positive widths.

## Deviations

The bounds concern the limiting marked arrivals. The upper bounds
depend on the path and the lower bound depends on the fixed weights.
-/

@[expose] public section
open Real Set MeasureTheory Filter Topology

namespace Asymptotics.GedWinner
open BhattRace BhattDepth BhattSigns
open BhattExperiment (Good Point smooth gap total side)

private theorem tangents (x : ℝ) :
    x + 1 / 10 ≤ (5 / 6) * loss (-x) ∧ 2 * x - 3 ≤ (5 / 6) * loss (-x) := by
  have h (r : ℝ) (hr : 0 < r) : r * (1 + (-eulerMascheroniConstant - -x - (r - 1))) ≤
      loss (-x) := by
    have he := mul_le_mul_of_nonneg_left
      (add_one_le_exp (-eulerMascheroniConstant - -x - log r)) hr.le
    rw [exp_sub, exp_log hr, mul_div_cancel₀ _ hr.ne'] at he
    exact le_trans (mul_le_mul_of_nonneg_left (by linarith [log_le_sub_one_of_pos hr]) hr.le) he
  constructor
  · linarith only [h (6 / 5) (by norm_num), eulerMascheroniConstant_lt_two_thirds]
  · linarith only [h (12 / 5) (by norm_num), eulerMascheroniConstant_lt_two_thirds]

private theorem geometric {t : ℝ} (ht : 0 < t) (A d : ℝ) (f : ℕ → ℝ)
    (hf : Summable f) (hn : ∀ i, 0 ≤ f i) {e : ℕ → ℕ} (he : Function.Injective e)
    (hb : ∀ i : ℕ, loss ((A + 6 / 5 * i - d) / t) ≤ f (e i)) :
    d - A + t / 10 ≤ ∑' i, f i ∧ 2 * (d - A) - 3 * t ≤ ∑' i, f i := by
  let r := exp (-(6/5 : ℝ) / t)
  let x := (d - A) / t
  have hr : r < 1 := exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (by norm_num) ht)
  have hr0 : 0 < r := exp_pos _
  have hg := (summable_geometric_of_lt_one hr0.le hr).mul_left (loss (-x))
  have hl := hg.tsum_le_tsum_of_inj e he (fun i _ ↦ hn i) (fun i ↦ by
    apply le_trans _ (hb i)
    dsimp only [loss, r, x]
    rw [← exp_nat_mul, ← exp_add]
    apply le_of_eq
    congr 1
    ring) hf
  rw [tsum_mul_left, tsum_geometric_of_lt_one hr0.le hr, ← div_eq_mul_inv] at hl
  have hb' : t * (1 - r) ≤ 6 / 5 := by
    have h := mul_le_mul_of_nonneg_right (add_one_le_exp (-(6/5:ℝ) / t)) ht.le
    rw [add_mul, div_mul_cancel₀ _ ht.ne'] at h
    unfold r
    linarith
  have hh : t * (5 / 6 * loss (-x)) ≤ ∑' i, f i := by
    apply le_trans _ hl
    apply (le_div_iff₀ (sub_pos.mpr hr)).mpr
    linarith only [mul_le_mul_of_nonneg_right hb' (loss_pos (-x)).le]
  have hx : x * t = d - A := div_mul_cancel₀ _ ht.ne'
  constructor
  · linarith only [mul_le_mul_of_nonneg_left (tangents x).1 ht.le, hh, hx]
  · linarith only [mul_le_mul_of_nonneg_left (tangents x).2 ht.le, hh, hx]

private theorem arrivals {w : Path} (hw : Good w) (held : Bool) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ b i, gap held w (idx w.1 b i) ≤ A + 6 / 5 * i := by
  obtain ⟨A,hA,hu⟩ := BhattBlocks.upper hw held
  refine ⟨A,hA,fun b i ↦ ?_⟩
  unfold gap
  rw [idx_sign hw.1 b i]
  apply le_of_tendsto ((depth_limit hw.2 _).sub (BhattExperiment.start_limit hw held b))
  filter_upwards [hu, eventually_ge_atTop (256 * (i+1))] with n hn hi
  exact (hn b i (by omega)).2

variable (a : Bool → ℝ) (held : Bool) {w : Path} {p : Point}

private theorem bounds (ha : ∀ b, 0 < a b) (hw : Good w) {A : ℝ}
    (hu : ∀ b i, gap held w (idx w.1 b i) ≤ A + 6 / 5 * i)
    (hp : 0 < p.2) (hc : 0 ≤ limit a held w p) :
    (a true + a false) * p.2 ≤ 20 * A ∧
    p.1.1 ∈ Icc (-(63 * A)) (63 * A) ∧ p.1.2 ∈ Icc (-(63 * A)) (63 * A) := by
  let f (b : Bool) (i : ℕ) := if w.1 i = b then penalty a held w p i else 0
  have hf (b : Bool) (i : ℕ) : 0 ≤ f b i := by
    unfold f
    split
    · exact (loss_pos _).le
    · exact le_rfl
  have hs (b : Bool) : Summable (f b) :=
    Summable.of_nonneg_of_le (hf b) (fun i ↦ by
      unfold f
      split
      · exact le_rfl
      · exact (loss_pos _).le) (summable a held ha hw hp)
  have he : f true + f false = penalty a held w p := by
    funext i
    simp only [Pi.add_apply, f]
    cases w.1 i <;> simp
  simp only [limit, ite_eq_left hp, ← he, Pi.add_apply, (hs true).tsum_add (hs false), total] at hc
  have hg (b : Bool) := geometric (mul_pos (ha b) hp) A (side p.1 b) (f b) (hs b) (hf b)
    (idx_strictMono hw.1 b).injective (fun i ↦ by
      unfold f penalty
      rw [idx_sign hw.1 b i, ite_eq_left rfl]
      exact kernel.decreasing (div_le_div_of_nonneg_right (sub_le_sub (hu b i) le_rfl)
        (mul_pos (ha b) hp).le))
  have hl := hg true
  have hr := hg false
  simp only [side, Bool.false_eq_true, ↓reduceIte] at hl hr
  have ht : (a true + a false) * p.2 ≤ 20 * A := by linarith only [hc, hl.1, hr.1]
  have h₁ := mul_pos (ha true) hp
  have h₂ := mul_pos (ha false) hp
  have hi : 0 ≤ ∑' i, f true i := tsum_nonneg (hf true)
  have hj : 0 ≤ ∑' i, f false i := tsum_nonneg (hf false)
  have hd₁ : p.1.1 ≤ 63 * A := by linarith only [ht, h₂, hl.2, hr.1, hc]
  have hd₂ : p.1.2 ≤ 63 * A := by linarith only [ht, h₁, hl.1, hr.2, hc]
  exact ⟨ht, ⟨by linarith only [hd₂, hc, hi, hj], hd₁⟩,
    by linarith only [hd₁, hc, hi, hj], hd₂⟩

private theorem contact (hw : Good w) (hp : p ∈ smooth held) :
    ∃ i, gap held w i = 0 ∧ total p.1 ≤ 2 * side p.1 (w.1 i) := by
  cases held
  · have hs (b : Bool) : gap false w (first w.1 b) = 0 := by
      unfold gap
      rw [show w.1 (first w.1 b) = b from idx_sign hw.1 b 0]
      simp [BhattExperiment.base, BhattExperiment.anchor]
    rcases le_total p.1.1 p.1.2 with hl | hr
    · refine ⟨first w.1 false, hs false, ?_⟩
      rw [show w.1 (first w.1 false) = false from idx_sign hw.1 false 0]
      simp only [total, side, Bool.false_eq_true, ↓reduceIte]
      linarith
    · refine ⟨first w.1 true, hs true, ?_⟩
      rw [show w.1 (first w.1 true) = true from idx_sign hw.1 true 0]
      simp only [total, side, ↓reduceIte]
      linarith
  · refine ⟨0, by simp [gap, BhattExperiment.base, BhattExperiment.anchor], ?_⟩
    unfold total side
    rw [hp.2 rfl, ite_self]
    linarith

/-- Every positive-width trial competitive with the hard fit has effective
total temperature strictly above one half, even with the mean held. -/
theorem width_gap (ha : ∀ b, 0 < a b) (hw : Good w) (hp : p ∈ smooth held)
    (hc : 0 ≤ limit a held w p) : 1 / 2 < (a true + a false) * p.2 := by
  obtain ⟨i,hi,hd⟩ := contact held hw hp
  let d := side p.1 (w.1 i)
  let t := a (w.1 i) * p.2
  have ht : 0 < t := mul_pos (ha _) hp.1
  have hh := (summable a held ha hw hp.1).le_tsum i (fun j _ ↦ (loss_pos _).le)
  rw [limit, ite_eq_left hp.1] at hc
  have h : loss ((0 - d) / t) ≤ 2 * d := by
    refine le_trans ?_ ((le_of_sub_nonneg hc).trans hd)
    unfold penalty at hh
    rw [hi] at hh
    exact hh
  have hd' : 0 < d := by linarith only [h, loss_pos ((0 - d) / t)]
  have hl : t ≤ (a true + a false) * p.2 := by
    apply mul_le_mul_of_nonneg_right _ hp.1.le
    cases w.1 i
    · exact le_add_of_nonneg_left (ha _).le
    · exact le_add_of_nonneg_right (ha _).le
  by_contra! he
  have hmul : 2 * d ≤ d / t := (le_div_iff₀ ht).mpr
    (by linarith only [mul_le_mul_of_nonneg_left (hl.trans he) hd'.le])
  rw [loss, zero_sub, neg_div] at h
  linarith only [h, hmul, eulerMascheroniConstant_lt_two_thirds,
    add_one_le_exp (-eulerMascheroniConstant - -(d / t))]

theorem window (ha : ∀ b, 0 < a b) (hw : Good w) :
    ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth held ∧
      ∀ p ∈ smooth held, 0 ≤ limit a held w p → p ∈ K := by
  obtain ⟨A,_,hu⟩ := arrivals hw held
  let D := a true + a false
  have hD : 0 < D := add_pos (ha _) (ha _)
  let M := 63 * A
  let K : Set Point :=
    ((Icc (-M) M ×ˢ Icc (-M) M) ×ˢ Icc ((1 / 2) / D) (20 * A / D)) ∩
    {p | held = true → p.1.1 = p.1.2}
  refine ⟨K, ?_, fun _ h ↦ ⟨lt_of_lt_of_le (div_pos (by norm_num) hD) h.1.2.1, h.2⟩, ?_⟩
  · apply ((isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc).inter_right
    cases held
    · simp
    · simp only [true_implies]
      exact isClosed_eq (by fun_prop) (by fun_prop)
  intro p hp hc
  obtain ⟨ht,hl,hr⟩ := bounds a held ha hw hu hp.1 hc
  refine ⟨⟨⟨hl,hr⟩, (div_le_iff₀ hD).mpr ?_, (le_div_iff₀ hD).mpr ?_⟩,hp.2⟩
  · rw [mul_comm]
    exact (width_gap a held ha hw hp hc).le
  · rw [mul_comm]
    exact ht

theorem attain (ha : ∀ b, 0 < a b) (hw : Good w) :
    ∃ p ∈ insert 0 (smooth held), IsMaxOn (limit a held w) (insert 0 (smooth held)) p := by
  obtain ⟨K,hK,hs,hc⟩ := window a held ha hw
  have h0 : limit a held w 0 = 0 := by simp [limit]
  by_cases h : ∃ p ∈ smooth held, 0 ≤ limit a held w p
  · obtain ⟨p,hp,hv⟩ := h
    let x := BhattSelector.encode held w
    obtain ⟨⟨y,q⟩,⟨hy,hq⟩,hm⟩ := UpperSemicontinuousOn.exists_isMaxOn
      ((singleton_nonempty x).prod (show K.Nonempty from ⟨p, hc p hp hv⟩))
      (isCompact_singleton.prod hK)
      ((usc a held).mono (fun _ h ↦ ⟨trivial,hs h.2⟩))
    change y = x at hy
    subst y
    have he (r : Point) (hr : r ∈ K) : limit a held w r ≤ limit a held w q := by
      have hh : envelope a x r ≤ envelope a x q := hm (show (x,r) ∈ {x} ×ˢ K from ⟨rfl,hr⟩)
      unfold x at hh
      rw [envelope_eq a held ha hw _ (hs hr), envelope_eq a held ha hw _ (hs hq),
        F_eq, EReal.coe_le_coe_iff] at hh
      exact hh
    have hq0 := hv.trans (he p (hc p hp hv))
    refine ⟨q, Or.inr (hs hq), ?_⟩
    intro r hr
    rcases hr with rfl | hr
    · exact h0.le.trans hq0
    rcases le_total (limit a held w r) 0 with hl | hl
    · exact hl.trans hq0
    exact he r (hc r hr hl)
  · push Not at h
    refine ⟨0, Or.inl rfl, ?_⟩
    intro r hr
    rcases hr with rfl | hr
    · exact le_rfl
    exact (h r hr).le.trans h0.ge

theorem spec (ha : ∀ b, 0 < a b) (hw : Good w) :
    winner a held ha w ∈ insert 0 (smooth held) ∧
      IsMaxOn (limit a held w) (insert 0 (smooth held)) (winner a held ha w) :=
  ⟨((choose a held ha).choose_spec.2 w).1,
    ((choose a held ha).choose_spec.2 w).2 hw (attain a held ha hw)⟩

/-- For a fixed positive side ratio, the two-edge Poisson experiment has
a unique maximizer almost surely, including in the held-mean chart. -/
theorem unique (ha : ∀ b, 0 < a b) : ∀ᵐ w ∂law,
    {p | p ∈ insert (0 : Point) (smooth held) ∧
      IsMaxOn (limit a held w) (insert 0 (smooth held)) p}.Subsingleton :=
  (experiment a held ha (measurable_value a held ha) fun _ hw ↦
    (spec a held ha hw).2.isLUB (spec a held ha hw).1).ae_smoothing_unique

/-- A tie with the uniform optimum is null. On a smooth win the temperature
is separated from zero by a deterministic constant. -/
theorem decision (ha : ∀ b, 0 < a b) : ∀ᵐ w ∂law,
    (winner a held ha w = 0 ∧ ∀ p ∈ smooth held, limit a held w p < 0) ∨
    (winner a held ha w ∈ smooth held ∧ 0 < value a held ha w ∧
      1 / 2 < (a true + a false) * (winner a held ha w).2) := by
  filter_upwards [BhattExperiment.good_ae, unique a held ha] with w hw hu
  obtain ⟨hp,hm⟩ := spec a held ha hw
  have h0 : limit a held w 0 = 0 := by simp [limit]
  have hlt (p : Point) (hp : p ∈ insert (0 : Point) (smooth held))
      (hne : p ≠ winner a held ha w) : limit a held w p < value a held ha w := by
    apply lt_of_not_ge
    intro h
    exact hne (hu (show p ∈ {q | q ∈ insert (0 : Point) (smooth held) ∧
        IsMaxOn (limit a held w) (insert 0 (smooth held)) q}
      from ⟨hp, fun _ hq ↦ (hm hq).trans h⟩) (spec a held ha hw))
  rcases hp with he | hp
  · left
    refine ⟨he, fun p hp ↦ ?_⟩
    have h := hlt p (Or.inr hp) (by
      rw [he]
      exact fun h ↦ lt_irrefl _ (show (0 : ℝ) < (0 : ℝ) by simpa [h] using hp.1))
    rwa [value, he, h0] at h
  · right
    have h := hlt 0 (Or.inl rfl) (fun h ↦ (lt_irrefl (0 : ℝ))
      (show 0 < (0 : ℝ) by simpa [← h] using hp.1))
    rw [h0] at h
    exact ⟨hp, h, width_gap a held ha hw hp h.le⟩

end Asymptotics.GedWinner
