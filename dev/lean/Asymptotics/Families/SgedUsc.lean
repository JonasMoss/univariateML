module

public import Asymptotics.Families.SgedData

set_option linter.style.header false

/-! # Upper semicontinuity of the free SGED sample likelihood

At feasible hard-side contacts we discard the nonnegative charge.
At infeasible limits Bernoulli's inequality bounds the support violation
by the product of temperature, side width and charge. A finite lower
bound on log likelihood would force the violation to vanish.

## Deviations

Joint upper semicontinuity is relative to positive total width and the
closed shape and skew intervals. The sample size is positive.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedData
open SgedFree Rate2EndpointCriterion
open Twopiece4GedProfilePath (gammaTerm gammaTerm_continuousOn)

variable {n : ℕ} {y : Fin n → ℝ} {x : Trial} {b : Bool} {r W d t : ℝ}

theorem charge_nn (y : Fin n → ℝ) (b : Bool) (r W d t : ℝ) :
    0 ≤ charge y b r W d t := by
  unfold charge
  split
  · exact le_rfl
  · exact Finset.sum_nonneg fun _ _ ↦ GedMoving.power_nonneg _ _ _ _ _

theorem ll_le (y : Fin n → ℝ) (x : Trial) : ll y x ≤ height n x :=
  sub_le_self _ (add_nonneg (charge_nn ..) (charge_nn ..))

theorem charge_bound (i : Fin n) (hr : 0 ≤ r) (hW : 0 < W) (ht : t ∈ Icc (0 : ℝ) n)
    (hc : covered y b r d t) :
    0 ≤ depth b n (y i) + d + r * W * t * charge y b r W d t := by
  by_cases hz : r * t = 0
  · simpa [charge, hz] using hc hz i
  have hr' := hr.lt_of_ne (Ne.symm (left_ne_zero_of_mul hz))
  have ht' := ht.1.lt_of_ne (Ne.symm (right_ne_zero_of_mul hz))
  have hn' := ht'.trans_le ht.2
  have ha := mul_pos hr' hW
  let u := 1 - (depth b n (y i) + d) / (n * (r*W))
  have h := one_add_mul_self_le_rpow_one_add
    (show -1 ≤ max u 0 - 1 by linarith only [le_max_right u 0])
    ((one_le_div ht').mpr ht.2)
  rw [add_sub_cancel] at h
  have he : edgePower n (r*W) d t (depth b n (y i)) ≤ charge y b r W d t := by
    rw [charge, ite_eq_right hz]
    exact Finset.single_le_sum (fun j _ ↦ GedMoving.power_nonneg n (r*W) d t (depth b n (y j)))
      (Finset.mem_univ i)
  have h' := h.trans he
  have h'' := mul_le_mul_of_nonneg_left (sub_le_sub_right (le_max_left u 0) 1)
    (div_pos hn' ht').le
  have heq : (n : ℝ) / t * (u - 1) = -(depth b n (y i) + d) / (r*W*t) := by
    unfold u
    field_simp
    ring
  rw [heq] at h''
  have := (div_le_iff₀ (mul_pos ha ht')).mp (h''.trans (by linarith only [h'] :
    (n : ℝ)/t * (max u 0 - 1) ≤ charge y b r W d t))
  linarith only [this]

theorem width_cont (n : ℕ) : Continuous (width n) := by
  unfold width totalWidth
  fun_prop

theorem height_eq (n : ℕ) (x : Trial) :
    height n x = -(n : ℝ) * log (width n x) + gammaTerm n x.2.2 := by
  simp only [height, BhattExperiment.drift, sub_zero, neg_div, sub_neg_eq_add,
    width, totalWidth]

private abbrev Pair (n : ℕ) := (Fin n → ℝ) × Trial

private theorem height_cont (n : ℕ) :
    ContinuousOn (fun z : Pair n ↦ height n z.2) (univ ×ˢ box n) := by
  simp_rw [height_eq]
  apply ContinuousOn.add
  · apply continuousOn_const.mul
    exact ((width_cont _).comp continuous_snd).continuousOn.log fun _ hz ↦ hz.2.2.2.ne'
  · exact (gammaTerm_continuousOn n (R := n)).comp (by fun_prop) fun _ hz ↦ hz.2.2.1

private theorem charge_minorant (b : Bool) (hn : 0 < n) (hx : x ∈ box n)
    {r d : Trial → ℝ} (hr : Continuous r) (hd : Continuous d) (hr' : 0 ≤ r x) :
    ∃ f : Pair n → ℝ, ContinuousAt f (y,x) ∧
      f (y,x) = charge y b (r x) (width n x) (d x) x.2.2 ∧
      ∀ᶠ z in 𝓝 (y,x), f z ≤ charge z.1 b (r z.2) (width n z.2) (d z.2) z.2.2.2 := by
  by_cases hz : r x * x.2.2 = 0
  · exact ⟨fun _ ↦ 0, continuousAt_const, (ite_eq_left hz).symm,
      Eventually.of_forall fun _ ↦ charge_nn ..⟩
  have hn' := Nat.cast_pos (α := ℝ) |>.mpr hn
  have hr0 := hr'.lt_of_ne (Ne.symm (left_ne_zero_of_mul hz))
  have ht := hx.2.1.1.lt_of_ne (Ne.symm (right_ne_zero_of_mul hz))
  let f (z : Pair n) := ∑ i, edgePower n (r z.2 * width n z.2) (d z.2) z.2.2.2
    (depth b n (z.1 i))
  refine ⟨f, ?_, (ite_eq_right hz).symm, ?_⟩
  · have hc := width_cont n
    have hw := hx.2.2
    refine tendsto_finsetSum _ fun i _ ↦ ?_
    unfold edgePower
    refine ContinuousAt.rpow ?_ ?_ (Or.inr (div_pos hn' ht))
    · have hdepth : Continuous (fun z : Pair n ↦ depth b n (z.1 i)) := by
        cases b <;> simp only [depth, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
      exact (continuousAt_const.sub ((hdepth.continuousAt.add (hd.comp
        continuous_snd).continuousAt).div
          (continuousAt_const.mul ((hr.comp continuous_snd).continuousAt.mul
            (hc.comp continuous_snd).continuousAt)) (mul_pos hn' (mul_pos hr0 hw)).ne')).max
        continuousAt_const
    · exact continuousAt_const.div (by fun_prop) ht.ne'
  · have h : Continuous (fun z : Pair n ↦ r z.2 * z.2.2.2) := by fun_prop
    filter_upwards [h.continuousAt.eventually_ne hz] with z zj
    exact (ite_eq_right zj).symm.le

private theorem violation {r d : Trial → ℝ} (hr : Continuous r) (hd : Continuous d)
    (hc : ¬ covered y b (r x) (d x) x.2.2) (C : ℝ) :
    ∀ᶠ z : Pair n in 𝓝 (y,x), z.2 ∈ box n → 0 ≤ r z.2 →
      covered z.1 b (r z.2) (d z.2) z.2.2.2 →
      C < charge z.1 b (r z.2) (width n z.2) (d z.2) z.2.2.2 := by
  unfold covered at hc
  push Not at hc
  obtain ⟨hz,i,hi⟩ := hc
  let F (z : Pair n) :=
    depth b n (z.1 i) + d z.2 + r z.2 * width n z.2 * z.2.2.2 * C
  have hf : Continuous F := by
    have hw := width_cont n
    cases b <;> simp only [F, depth, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have h : F (y,x) < 0 := by
    simp only [F, mul_right_comm (r x) (width n x), hz, zero_mul, add_zero]
    exact hi
  filter_upwards [hf.continuousAt.eventually (gt_mem_nhds h)] with z hz
  intro hx hr hg
  by_contra! hle
  have hs := charge_bound i hr hx.2.2 hx.2.1 hg
  exact hz.not_ge (hs.trans (add_le_add_right
    (mul_le_mul_of_nonneg_left hle (mul_nonneg (mul_nonneg hr hx.2.2.le) hx.2.1.1)) _))

/-- Joint upper semicontinuity, including both translated half faces
and the uniform face. -/
theorem usc (hn : 0 < n) :
    UpperSemicontinuousOn (Function.uncurry (value (n := n))) (univ ×ˢ box n) := by
  rintro ⟨y,x⟩ ⟨_,hx⟩ a ha
  change x ∈ box n at hx
  change value y x < a at ha
  obtain ⟨B,hB,ha'⟩ := EReal.exists_between_coe_real ha
  have hh := height_cont n (y,x) (show (y,x) ∈ univ ×ˢ box n from ⟨trivial,hx⟩)
  suffices ∀ᶠ z : Pair n in 𝓝[univ ×ˢ box n] (y,x), feasible z.1 z.2 → ll z.1 z.2 < B by
    filter_upwards [this] with z hz
    change value z.1 z.2 < a
    unfold value
    split
    · next h => exact (EReal.coe_lt_coe_iff.mpr (hz h)).trans ha'
    · exact (EReal.bot_lt_coe _).trans ha'
  by_cases hg : feasible y x
  · obtain ⟨l,hl,hl',hl''⟩ := charge_minorant (y := y) true hn hx
      (r := fun p ↦ p.2.1) (d := fun p ↦ p.1.1) (by fun_prop) (by fun_prop) hx.1.1
    obtain ⟨r,hr,hr',hr''⟩ := charge_minorant (y := y) false hn hx
      (r := fun p ↦ 1 - p.2.1) (d := fun p ↦ p.1.2) (by fun_prop) (by fun_prop)
      (sub_nonneg.mpr hx.1.2)
    have h := hh.sub (hl.add hr).continuousWithinAt
    have hv : height n x - (l (y,x) + r (y,x)) < B := by
      rw [hl',hr']
      rw [value, ite_eq_left hg, EReal.coe_lt_coe_iff] at hB
      exact hB
    filter_upwards [h.eventually (gt_mem_nhds hv), eventually_nhdsWithin_of_eventually_nhds hl'',
      eventually_nhdsWithin_of_eventually_nhds hr''] with z hz hz' hz''
    exact fun _ ↦ lt_of_le_of_lt (sub_le_sub_left (add_le_add hz' hz'') _) hz
  have ht := hh.eventually (gt_mem_nhds (lt_add_one (height n x)))
  by_cases hc : covered y true x.2.1 x.1.1 x.2.2
  · have hf : ¬ covered y false (1 - x.2.1) x.1.2 x.2.2 := fun h ↦ hg ⟨hx,hc,h⟩
    have he := violation (r := fun p ↦ 1 - p.2.1) (d := fun p ↦ p.1.2)
      (by fun_prop) (by fun_prop) hf (height n x + 1 - B)
    filter_upwards [ht, eventually_nhdsWithin_of_eventually_nhds he] with z hz hz'
    intro h
    have hv := (hz' h.1 (sub_nonneg.mpr h.1.1.2) h.2.2).trans_le
      (le_add_of_nonneg_left (charge_nn z.1 true z.2.2.1 (width n z.2) z.2.1.1 z.2.2.2))
    change height n z.2 < height n x + 1 at hz
    unfold ll
    linarith only [hv,hz]
  · have he := violation (r := fun p ↦ p.2.1) (d := fun p ↦ p.1.1)
      (by fun_prop) (by fun_prop) hc (height n x + 1 - B)
    filter_upwards [ht, eventually_nhdsWithin_of_eventually_nhds he] with z hz hz'
    intro h
    have hv := (hz' h.1 h.1.1.1 h.2.1).trans_le
      (le_add_of_nonneg_right (charge_nn z.1 false (1 - z.2.2.1) (width n z.2) z.2.1.2 z.2.2.2))
    change height n z.2 < height n x + 1 at hz
    unfold ll
    linarith only [hv,hz]

end Asymptotics.SgedData
