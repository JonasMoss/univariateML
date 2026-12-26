module

public import Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.FKMLUniformSingle
import all Asymptotics.Families.FKMLUniformRates
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two moving endpoints for FKML at uniform truth

## Deviations
The center is held. The moving points are feasible trials, not estimates.
The likelihood comparison retains an explicit moving-density remainder.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {S m v : ℝ} {N : ℕ → ℕ}

/-- Transfer any finite scaled reach errors and common scale displacement
to the shape coordinates, including the finer contrast. -/
theorem shape_rates {q : ℕ → Chart} {e : ℝ × ℝ} (hs : 0 < S)
    (hn : Tendsto N atTop atTop)
    (hp : ∀ᶠ j in atTop, 0 < (q j).1.2)
    (hv : Tendsto (fun j ↦ √(N j : ℝ) * (1 - (q j).1.2 / S)) atTop (𝓝 v))
    (hr : ∀ b, Tendsto (fun j ↦ (N j : ℝ) * (S - reach b (q j))) atTop (𝓝 (pick b e))) :
    (∀ b, Tendsto (fun j ↦ √(N j : ℝ) * (1 - shape b (q j))) atTop (𝓝 v)) ∧
    Tendsto (fun j ↦ (N j : ℝ) * (shape false (q j) - shape true (q j)))
      atTop (𝓝 ((e.1 - e.2) / S)) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have hroot := tendsto_sqrt_atTop.comp hN
  have hR (b) := unscale hN (hr b)
  have hc : Tendsto (fun j ↦ (q j).1.2 / S) atTop (𝓝 1) := unscale hroot hv
  have hd (b) : Tendsto (fun j ↦ (N j : ℝ) * (shape b (q j) - (q j).1.2/S))
      atTop (𝓝 (pick b e / S)) := by
    have hh := ((hr b).mul hc).div (hR b) hs.ne'
    rw [mul_one] at hh
    refine hh.congr' ?_
    filter_upwards [hp,(hR b).eventually (lt_mem_nhds hs)] with j hj h
    have ha : shape b (q j) ≠ 0 := by
      intro he
      simp [reach,he] at h
    change (N j : ℝ) * (S - reach b (q j)) * ((q j).1.2 / S) / reach b (q j) = _
    unfold reach
    field_simp
  constructor
  · intro b
    have hh := hv.sub ((hd b).div_atTop hroot)
    rw [sub_zero] at hh
    refine hh.congr' ?_
    filter_upwards [hN.eventually (eventually_gt_atTop 0)] with j hj
    have he : (N j : ℝ) / √(N j : ℝ) = √(N j : ℝ) :=
      (div_eq_iff (sqrt_pos.mpr hj).ne').mpr (mul_self_sqrt hj.le).symm
    simp only [Function.comp_apply]
    rw [mul_div_right_comm,he]
    ring
  · have hh := (hd false).sub (hd true)
    rw [← sub_div] at hh
    exact hh.congr fun j ↦ by ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω}

def level (v : ℝ) (n : ℕ) := 1 - v / √(n : ℝ)

def cleared (b : Bool) (n : ℕ) (w : Ω) :=
  radius y m b n w + (1 / (n : ℝ)) / n

def moving (v : ℝ) (n : ℕ) (w : Ω) : Chart :=
  let s := S * level v n
  ((m,s),s / cleared y false n w,s / cleared y true n w)

theorem cleared_limit (hn : Tendsto N atTop atTop) {e : ℝ × ℝ}
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) (b : Bool) :
    Tendsto (fun j ↦ (N j : ℝ) * (S - cleared y b (N j) w)) atTop (𝓝 (pick b e)) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have h := ((pick_cont b).continuousAt.tendsto.comp he).sub
    ((tendsto_const_nhds (x := (1:ℝ))).div_atTop hN)
  rw [sub_zero] at h
  refine h.congr' ?_
  filter_upwards [hN.eventually (eventually_gt_atTop 0)] with j hj
  simp only [Function.comp_apply,picked,cleared]
  field_simp
  ring

theorem level_limit (hn : Tendsto N atTop atTop) (v : ℝ) :
    Tendsto (fun j ↦ level v (N j)) atTop (𝓝 1) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  simpa only [sub_zero,level,Function.comp_apply] using (tendsto_const_nhds (x := (1:ℝ))).sub
    ((tendsto_const_nhds (x := v)).div_atTop (tendsto_sqrt_atTop.comp hN))

private theorem level_eq {n : ℕ} (hn : 0 < n) (v : ℝ) :
    √(n : ℝ) * (1 - level v n) = v := by
  unfold level
  rw [sub_sub_cancel,mul_div_cancel₀ _ (by positivity)]

theorem moving_trial (hs : 0 < S) (hv : 0 < v) (hn : Tendsto N atTop atTop) {e : ℝ × ℝ}
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) :
    let q := fun j ↦ moving y v (N j) w
    (∀ᶠ j in atTop, q j ∈ centered m (fun _ ↦ true) ∧ Positive y (N j) w (q j) ∧
      ∀ b, shape b (q j) ∈ Ioo (0:ℝ) 1 ∧ reach b (q j) = cleared y b (N j) w) ∧
    (∀ b, Tendsto (fun j ↦ √(N j : ℝ) * (1 - shape b (q j))) atTop (𝓝 v)) ∧
    Tendsto (fun j ↦ (N j : ℝ) * (shape false (q j) - shape true (q j)))
      atTop (𝓝 ((e.1 - e.2) / S)) := by
  intro q
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have h0 := hn.eventually (eventually_gt_atTop 0)
  have hp : ∀ᶠ j in atTop, 0 < (q j).1.2 :=
    ((level_limit hn v).eventually (lt_mem_nhds zero_lt_one)).mono fun j hj ↦ mul_pos hs hj
  have hc : Tendsto (fun j ↦ √(N j : ℝ) * (1 - (q j).1.2 / S)) atTop (𝓝 v) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [h0] with j hj
    simp only [q,moving,mul_div_cancel_left₀ _ hs.ne',level_eq hj]
  have hm (b : Bool) : ∀ᶠ j in atTop, 0 < shape b (q j) ∧
      reach b (q j) = cleared y b (N j) w := by
    filter_upwards [hp,(unscale hN (cleared_limit y hn he b)).eventually
      (lt_mem_nhds hs)] with j hj hr
    have ha : shape b (q j) = (q j).1.2 / cleared y b (N j) w := by cases b <;> rfl
    rw [reach,ha,div_div_cancel₀ hj.ne']
    exact ⟨div_pos hj hr,rfl⟩
  have ht := shape_rates (q:=q) (e:=e) hs hn hp hc (fun b ↦
    (cleared_limit y hn he b).congr' ((hm b).mono fun j hj ↦ by simp only [hj.2]))
  have hu (b : Bool) : ∀ᶠ j in atTop, shape b (q j) ∈ Ioo (0:ℝ) 1 ∧
      reach b (q j) = cleared y b (N j) w := by
    filter_upwards [hm b,(ht.1 b).eventually (lt_mem_nhds hv)] with j hj h
    exact ⟨⟨hj.1,sub_pos.mp (pos_of_mul_pos_right h (sqrt_nonneg _))⟩,hj.2⟩
  refine ⟨?_,ht⟩
  filter_upwards [hp,h0,hu false,hu true] with j hj hn' hl hr
  have hd : q j ∈ domain :=
    ⟨hj,⟨(by norm_num : (-1:ℝ) ≤ 0).trans hl.1.1.le,hl.1.2.le⟩,
      ⟨(by norm_num : (-1:ℝ) ≤ 0).trans hr.1.1.le,hr.1.2.le⟩⟩
  refine ⟨⟨hd,⟨rfl,trivial⟩,trivial,trivial⟩,?_,by rintro (_|_) <;> assumption⟩
  intro i
  have hb (b : Bool) : -orient b m (y.obs i w) < cleared y b (N j) w :=
    ((radius_spec y b m hn' w).1 i).trans_lt (lt_add_of_pos_right _ (by positivity))
  apply (density_pos_iff hd).mpr
  have hL := (hb false).trans_eq hl.2.symm
  have hR := (hb true).trans_eq hr.2.symm
  simp only [orient,Bool.false_eq_true,ite_false,ite_true,neg_sub] at hL hR
  exact ⟨Or.inr (Or.inl hL),Or.inr (Or.inl hR)⟩

theorem moving_shift (hs : 0 < S) (v : ℝ) (hn : Tendsto N atTop atTop) {e : ℝ × ℝ}
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) (b : Bool) :
    Tendsto (fun j ↦ (N j : ℝ) * (shape b (moving y v (N j) w) - level v (N j)))
      atTop (𝓝 (pick b e / S)) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have ht := cleared_limit y hn he b
  have h := (ht.mul (level_limit hn v)).div (unscale hN ht) hs.ne'
  rw [mul_one] at h
  refine h.congr' ?_
  filter_upwards [(unscale hN ht).eventually (lt_mem_nhds hs)] with j hj
  simp only [Pi.div_apply]
  rw [show shape b (moving y v (N j) w) = S * level v (N j) / cleared y b (N j) w by
    cases b <;> rfl]
  field_simp

/-- Difference of log densities at identical center and scale, after
subtracting the mean first-order contribution of each shape increment. -/
def motionError (v : ℝ) (n : ℕ) (w : Ω) :=
  let q := moving y v n w
  let a := level v n
  ∑ i : Fin n, (log (density (y.obs i w) q) -
    log (density (y.obs i w) (diagonal m S a)) -
    ((shape false q - a) + (shape true q - a)) / 2)

private theorem motion_identity {n : ℕ} (hp : Positive y n w (moving y v n w))
    (hd : Positive y n w (diagonal m S (level v n))) :
    gain y S n w (moving y v n w) - motionError y v n w =
      gain y S n w (diagonal m S (level v n)) +
      ((n:ℝ) * (shape false (moving y v n w) - level v n) +
        (n:ℝ) * (shape true (moving y v n w) - level v n)) / 2 := by
  simp only [motionError,gain,Real.log_prod (fun i _ ↦ (hp i).ne'),
    Real.log_prod (fun i _ ↦ (hd i).ne'),Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

private theorem diagonal_path (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ z : ℝ,
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      ∀ v : ℝ, 0 < v →
        (∀ᶠ j in atTop, Positive y (N j) w (diagonal m S (level v (N j)))) ∧
        Tendsto (fun j ↦ gain y S (N j) w (diagonal m S (level v (N j)))) atTop
          (𝓝 (Alias.quadratic z v)) := by
  filter_upwards [ae_all_iff.mpr fun k : ℕ ↦
    (diagonal_expansion y hs (one_div_pos.mpr (show 0 < (k:ℝ)+1 by positivity))).choose_spec.2.2]
    with w hw N hn z hz v hv
  let Z := fun j ↦ normalizedScore y (common m S) (N j) w
  let G := fun j ↦ gain y S (N j) w (diagonal m S (level v (N j)))
  have hb (k : ℕ) : ∀ᶠ j in atTop,
      Positive y (N j) w (diagonal m S (level v (N j))) ∧
      |G j - Alias.quadratic (Z j) v| ≤ 1/((k:ℝ)+1)*v^2 := by
    let a := diagonal_expansion y hs (one_div_pos.mpr (show 0 < (k:ℝ)+1 by positivity))
    have ht := (level_limit hn v).eventually (lt_mem_nhds
      (show 1 - a.choose < 1 by linarith [a.choose_spec.1]))
    filter_upwards [ht,hn.eventually (hw k),hn.eventually (eventually_gt_atTop 0)]
      with j hj h h0
    have hl : level v (N j) ≤ 1 := sub_le_self _ (by positivity)
    have hu := h _ ⟨hj.le,hl⟩
    simpa only [level_eq h0] using hu
  refine ⟨(hb 0).mono fun _ h ↦ h.1,?_⟩
  have hd : Tendsto (fun j ↦ G j - Alias.quadratic (Z j) v) atTop (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have ht := tendsto_one_div_add_atTop_nhds_zero_nat.mul_const (v^2)
    rw [zero_mul] at ht
    obtain ⟨k,hk⟩ := (ht.eventually (gt_mem_nhds hε)).exists
    filter_upwards [hb k] with j hj
    rw [Real.dist_eq,sub_zero]
    exact hj.2.trans_lt hk
  have hq : Tendsto (fun j ↦ Alias.quadratic (Z j) v) atTop (𝓝 (Alias.quadratic z v)) :=
    (hz.const_mul v).sub_const _
  simpa only [sub_add_cancel,zero_add] using hd.add hq

theorem moving_expansion (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ e z,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      ∀ v : ℝ, 0 < v →
      Tendsto (fun j ↦ gain y S (N j) w (moving y v (N j) w) - motionError y v (N j) w)
        atTop (𝓝 (Alias.quadratic z v + (e.1 + e.2)/(2*S))) := by
  filter_upwards [diagonal_path y hs] with w hw N hn e z he hz v hv
  obtain ⟨hp,hg⟩ := hw N hn z hz v hv
  have hl := moving_shift y hs v hn he false
  have hr := moving_shift y hs v hn he true
  rw [show (e.1 + e.2)/(2*S) = (pick false e / S + pick true e / S)/2 by simp [pick]; ring]
  refine (hg.add ((hl.add hr).div_const 2)).congr' ?_
  filter_upwards [hp,(moving_trial y hs hv hn he).1] with j hj hk
  exact (motion_identity y hk.2.1 hj).symm

variable [IsProbabilityMeasure P]

private theorem best_path (hs : 0 < S) {q : Bool → ℕ → Ω → Chart} (hf : BoundaryFits y q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ e,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ (profile y q (N j) w).2.2) atTop (𝓝 ((e.1 + e.2)/S)) := by
  filter_upwards [path y false hs _ (hf false),path y true hs _ (hf true)]
    with w hl hr N hn e he
  have hc : Continuous (fun z : ℝ × ℝ × ℝ × ℝ ↦ z.2.2.2) := by fun_prop
  have h := ((hc.tendsto _).comp (hl N hn e he)).max ((hc.tendsto _).comp (hr N hn e he))
  have hm : max (singleLimit false S e).2.2.2 (singleLimit true S e).2.2.2 =
      (e.1 + e.2)/S := by
    simp only [singleLimit,pick,Bool.not_false,Bool.not_true,ite_true,Bool.false_eq_true,
      ite_false,min_comm e.2 e.1]
    rcases le_total e.1 e.2 with hu|hu
    · rw [min_eq_left hu,max_eq_left (div_le_div_of_nonneg_right (by linarith) hs.le)]
    · rw [min_eq_right hu,max_eq_right (div_le_div_of_nonneg_right (by linarith) hs.le)]
      ring
  rw [← hm]
  exact h

/-- Comparing on the same sample cancels the endpoint gain. -/
theorem excess_limit (hs : 0 < S) {q : Bool → ℕ → Ω → Chart} (hf : BoundaryFits y q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ e z,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      ∀ v : ℝ, 0 < v →
      Tendsto (fun j ↦ 2 * (gain y S (N j) w (moving y v (N j) w) -
        motionError y v (N j) w) - (profile y q (N j) w).2.2)
        atTop (𝓝 (2 * Alias.quadratic z v)) := by
  filter_upwards [moving_expansion y hs,best_path y hs hf] with w hw hb N hn e z he hz v hv
  have h := ((hw N hn.tendsto_atTop e z he hz v hv).const_mul 2).sub (hb N hn e he)
  rw [show 2 * (Alias.quadratic z v + (e.1 + e.2)/(2*S)) - (e.1 + e.2)/S =
    2 * Alias.quadratic z v by ring] at h
  exact h

/-- A one-sided bound at just one trial suffices. The bound is an
explicit hypothesis, and need not hold uniformly over the fitted square. -/
theorem interior_of_motion (hs : 0 < S) {q : Bool → ℕ → Ω → Chart} (hf : BoundaryFits y q) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ e z,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < z → ∀ r : ℝ, -(z^2 / (2 * Alias.information)) < r →
      (∀ᶠ j in atTop, r ≤ motionError y (z / Alias.information) (N j) w) →
      ∀ᶠ j in atTop, ∀ p ∈ centered m (fun _ ↦ true),
        IsMaxOn (extendedTotal y logE (N j) w) (centered m (fun _ ↦ true)) p →
        ∀ b, shape b p < 1 := by
  filter_upwards [excess_limit y hs hf,hf false,hf true]
    with w hw hl hr N hn e z he hz hpos r hg hm
  have hi := Alias.info_pos
  let v := z / Alias.information
  have hv : 0 < v := div_pos hpos hi
  have hq : Alias.quadratic z v = z^2 / (2 * Alias.information) := by
    unfold Alias.quadratic v
    field_simp
    ring
  have hw' := (hw N hn e z he hz v hv).eventually
    (lt_mem_nhds (show -(2*r) < 2 * Alias.quadratic z v by linarith))
  have ht := (moving_trial y hs hv hn.tendsto_atTop he).1
  filter_upwards [hw',ht,hm,hn.tendsto_atTop.eventually hl,hn.tendsto_atTop.eventually hr]
    with j hj ht' hm' hl' hr' p hp hmax b
  obtain ⟨hvalid,hle⟩ := full_compare y hp hmax ht'.1 ht'.2.1
  have hu : shape b p ≤ 1 := by
    cases b
    · exact hp.1.2.1.2
    · exact hp.1.2.2.2
  apply hu.lt_of_ne
  intro hb
  have hbound := boundary_upper y (q:=q) (by rintro (_|_) <;> assumption) hp hvalid b hb
  change r ≤ motionError y v (N j) w at hm'
  linarith

private theorem tangent {a b c d : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hc : 0 < c) (hd : 0 < d) :
    (a * (log c - log a) + b * (log d - log b)) / (a+b) ≤ log (c+d) - log (a+b) := by
  have aux {u t : ℝ} (hu : 0 < u) (ht : 0 < t) :
      u * (log t - log u + log (a+b) - log (c+d)) ≤ t * (a+b) / (c+d) - u := by
    have h := log_le_sub_one_of_pos (show 0 < t * (a+b) / (u * (c+d)) by positivity)
    rw [log_div (by positivity) (by positivity),log_mul ht.ne' (by positivity),
      log_mul hu.ne' (by positivity)] at h
    have h' := mul_le_mul_of_nonneg_left h hu.le
    rw [mul_sub,mul_sub u _ 1,← mul_div_assoc,mul_div_mul_left _ _ hu.ne'] at h'
    linarith
  have he : c * (a+b) / (c+d) + d * (a+b) / (c+d) = a+b := by
    rw [← add_div,← add_mul,mul_div_cancel_left₀ _ (by positivity)]
  rw [div_le_iff₀ (by positivity)]
  linarith [aux ha hc,aux hb hd]

/-- Per-side change in log quantile slope, split into a shape shift
at the moving rank and a spatial correction. -/
def rankChange (a s p u : ℝ) :=
  (a-s) * (-log p) + (1-s) * (log p - log u)

def rankBound (q : Chart) (s p u : ℝ) :=
  let l := p ^ (q.2.1-1)
  let r := (1-p) ^ (q.2.2-1)
  (l * rankChange q.2.1 s p u + r * rankChange q.2.2 s (1-p) (1-u)) / (l+r)

theorem rank_lower {q : Chart} {a p u x : ℝ} (hq : q ∈ domain)
    (hd : diagonal m S a ∈ domain) (hs : q.1.2 = S * a)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (hx : physical q p = x) (hy : physical (diagonal m S a) u = x) :
    rankBound q a p u ≤ log (density x q) - log (density x (diagonal m S a)) := by
  have hl := hp.1
  have hr := sub_pos.mpr hp.2
  have hL := hu.1
  have hR := sub_pos.mpr hu.2
  have h0 : 0 < S*a := hd.1
  have h := tangent (rpow_pos_of_pos hl (q.2.1-1)) (rpow_pos_of_pos hr (q.2.2-1))
    (rpow_pos_of_pos hL (a-1)) (rpow_pos_of_pos hR (a-1))
  have he {p u : ℝ} (hp : 0 < p) (hu : 0 < u) (b : ℝ) :
      log (u ^ (a-1)) - log (p ^ (b-1)) = rankChange b a p u := by
    rw [log_rpow hu,log_rpow hp,rankChange]
    ring
  rw [he hl hL,he hr hR] at h
  have h1 := density_on hq hp
  have h2 := density_on hd hu
  rw [hx] at h1
  rw [hy] at h2
  rw [h1,h2]
  simp only [weight,diagonal,hs,log_inv,log_mul h0.ne' (by positivity :
    p ^ (q.2.1-1) + (1-p) ^ (q.2.2-1) ≠ 0),
    log_mul h0.ne' (by positivity : u ^ (a-1) + (1-u) ^ (a-1) ≠ 0)]
  exact h.trans_eq (by ring)

omit [IsProbabilityMeasure P] in
theorem motion_lower (hs : 0 < S) (hv : 0 < v) (hn : Tendsto N atTop atTop)
    {e : ℝ × ℝ} (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e))
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) :
    ∀ᶠ j in atTop,
      let q := moving y v (N j) w
      let s := level v (N j)
      ∃ p u : Fin (N j) → ℝ,
        (∀ i, p i ∈ Ioo (0:ℝ) 1 ∧ physical q (p i) = y.obs i w) ∧
        (∀ i, u i ∈ Ioo (0:ℝ) 1 ∧ physical (diagonal m S s) (u i) = y.obs i w) ∧
        (∑ i, (rankBound q s (p i) (u i) -
          ((shape false q - s) + (shape true q - s))/2)) ≤ motionError y v (N j) w := by
  filter_upwards [(moving_trial y hs hv hn he).1,
    (level_limit hn v).eventually (lt_mem_nhds (by norm_num : (1:ℝ)/2 < 1))]
    with j hj h
  intro q s
  have ha : s ∈ Icc (1/2:ℝ) 1 := ⟨h.le,sub_le_self _ (by positivity)⟩
  have hd := (diagonal_mem m hs ha).1
  have hq : q ∈ domain := hj.1.1
  have hp (i : Fin (N j)) : ∃ p ∈ Ioo (0:ℝ) 1, physical q p = y.obs i w := by
    obtain ⟨hl,hr⟩ := (density_pos_iff hq).mp (hj.2.1 i)
    apply interior_witness hq
    · have hh : q.2.1 < 1 := (hj.2.2 false).1.2
      unfold side at hl
      exact hl.imp_right (fun h ↦ h.resolve_right fun h' ↦ hh.ne h'.2)
    · have hh : q.2.2 < 1 := (hj.2.2 true).1.2
      unfold side at hr
      exact hr.imp_right (fun h ↦ h.resolve_right fun h' ↦ hh.ne h'.2)
  have hu (i : Fin (N j)) : ∃ u ∈ Ioo (0:ℝ) 1,
      physical (diagonal m S s) u = y.obs i w := by
    have hs' : 0 < s := by linarith [ha.1]
    apply interior_witness hd
    · right
      change m - y.obs i w < S*s/s
      rw [mul_div_cancel_right₀ _ hs'.ne']
      linarith [(hx i).1]
    · right
      change y.obs i w - m < S*s/s
      rw [mul_div_cancel_right₀ _ hs'.ne']
      linarith [(hx i).2]
  choose p hP h1 using hp
  choose u hU h2 using hu
  refine ⟨p,u,fun i ↦ ⟨hP i,h1 i⟩,fun i ↦ ⟨hU i,h2 i⟩,?_⟩
  exact Finset.sum_le_sum fun i _ ↦
    sub_le_sub (rank_lower hq hd rfl (hP i) (hU i) (h1 i) (h2 i)) (le_refl _)

end Asymptotics.FKMLGlobal.Uniform
