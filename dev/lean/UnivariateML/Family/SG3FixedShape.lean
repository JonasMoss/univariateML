module

public import UnivariateML.Generic.SG3HalfTrace
public import UnivariateML.Generic.SG3Localization
public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic

/-!
# SGED joint localization at fixed positive shape

The join, inverse total width and signed skew are independent
coordinates. The clipped side factors give the half envelope on the
closed skew interval.
-/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.SG3FixedShape

private def sign (b : Bool) : ℝ := if b then 1 else -1

private noncomputable def factor (p x c u z : ℝ) (b : Bool) : ℝ :=
  SG3HalfTrace.side p (sign b * ((x-c)*u)) ((1+sign b*z)/2)

/-- The fixed-shape likelihood extended to its two zero-width sides. -/
@[no_expose] noncomputable def height {n : ℕ} (x : Fin n → ℝ) (p : ℝ) (cuz : ℝ × ℝ × ℝ) :=
  (cuz.2.1 / Gamma (1+1/p)) ^ n *
    ∏ i : Fin n × Bool, factor p (x i.1) cuz.1 cuz.2.1 cuz.2.2 i.2

private theorem peak_pos {p u : ℝ} (hp : 0 < p) (hu : 0 < u) :
    0 < u / Gamma (1+1/p) := div_pos hu (Gamma_pos_of_pos (by positivity))

private theorem factor_nonneg (p x c u z : ℝ) (b : Bool) : 0 ≤ factor p x c u z b :=
  SG3HalfTrace.side_nonneg _ _ _

private theorem factor_le_one (p x c u z : ℝ) (b : Bool) : factor p x c u z b ≤ 1 :=
  SG3HalfTrace.side_le_one _ _ _

private theorem height_nonneg {n : ℕ} (x : Fin n → ℝ) {p u : ℝ}
    (hp : 0 < p) (hu : 0 < u) (c z : ℝ) : 0 ≤ height x p (c,u,z) := by
  unfold height
  exact mul_nonneg (pow_nonneg (peak_pos hp hu).le _) (Finset.prod_nonneg fun _ _ ↦
    factor_nonneg _ _ _ _ _ _)

private theorem height_pos {n : ℕ} (x : Fin n → ℝ) {p u z : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hz : z ∈ Ioo (-1 : ℝ) 1) (c : ℝ) :
    0 < height x p (c,u,z) := by
  unfold height
  apply mul_pos (pow_pos (peak_pos hp hu) _)
  apply Finset.prod_pos
  rintro ⟨i,b⟩ _
  unfold factor
  have hw : 0 < (1+sign b*z)/2 := by
    cases b
    · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
      linarith [hz.2]
    · simp only [sign, ite_true, one_mul]
      linarith [hz.1]
  rw [SG3HalfTrace.side, ite_eq_left hw]
  exact exp_pos _

private theorem height_usc {n : ℕ} (x : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    UpperSemicontinuousOn (height x p) (univ ×ˢ Ici (0 : ℝ) ×ˢ (univ : Set ℝ)) := by
  unfold height factor
  apply SG3HalfTrace.upperSemicontinuousOn_product hp
  · fun_prop
  · intro a ha
    exact pow_nonneg (div_nonneg ha.2.1 (Gamma_pos_of_pos (by positivity)).le) _
  · intro i
    fun_prop
  · intro i
    fun_prop

private theorem height_at_zero {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (p c z : ℝ) :
    height x p (c,0,z) = 0 := by simp [height, zero_pow hn.ne']

private theorem clipped_factor_mono {p x c u z l h : ℝ} (b : Bool)
    (hp : 0 < p) (hu : 0 ≤ u) (hx : x ∈ Icc l h) :
    factor p x c u z b ≤ factor p x (min h (max l c)) u z b := by
  let m := min h (max l c)
  have hlh : l ≤ h := hx.1.trans hx.2
  change factor p x c u z b ≤ factor p x m u z b
  by_cases hl : c ≤ l
  · have hm : m = l := by simp [m, max_eq_left hl, min_eq_right hlh]
    rw [hm]
    unfold factor
    cases b
    · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
      rw [SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr (mul_nonneg
        (sub_nonneg.mpr (hl.trans hx.1)) hu)),
        SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr (mul_nonneg (sub_nonneg.mpr hx.1) hu))]
    · simp only [sign, ite_true, one_mul]
      exact SG3HalfTrace.side_antitone hp _
        (mul_le_mul_of_nonneg_right (sub_le_sub_left hl _) hu)
  · have hl' := (le_of_not_ge hl)
    by_cases hh : c ≤ h
    · have hm : m = c := by simp [m, max_eq_right hl', min_eq_right hh]
      rw [hm]
    · have hh' := le_of_not_ge hh
      have hm : m = h := by simp [m, max_eq_right hl', min_eq_left hh']
      rw [hm]
      unfold factor
      cases b
      · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
        exact SG3HalfTrace.side_antitone hp _
          (neg_le_neg (mul_le_mul_of_nonneg_right (sub_le_sub_left hh' _) hu))
      · simp only [sign, ite_true, one_mul]
        rw [SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg
          (sub_nonpos.mpr (hx.2.trans hh')) hu),
          SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx.2) hu)]

private theorem clamp_height {n : ℕ} (x : Fin n → ℝ) {p u c z l h : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hx : ∀ i, x i ∈ Icc l h) :
    height x p (c,u,z) ≤ height x p (min h (max l c),u,z) := by
  unfold height
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg (peak_pos hp hu).le _)
  exact Finset.prod_le_prod₀ (fun _ _ ↦ factor_nonneg _ _ _ _ _ _)
    (fun i _ ↦ clipped_factor_mono i.2 hp hu.le (hx i.1))

/-- Any one residual gives a common upper bound over all finite and
limiting skews at fixed inverse width. -/
theorem separated_height_bound {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {p c u z : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hz : z ∈ Icc (-1 : ℝ) 1) :
    height x p (c,u,z) ≤ (u / Gamma (1+1/p)) ^ n * exp (-((|x i-c| * u)^p)) := by
  let j : Fin n × Bool := (i, decide (c ≤ x i))
  let f : Fin n × Bool → ℝ := fun a ↦ factor p (x a.1) c u z a.2
  unfold height
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg (peak_pos hp hu).le _)
  change (∏ a, f a) ≤ _
  rw [← Finset.mul_prod_erase Finset.univ f (Finset.mem_univ j)]
  refine (mul_le_of_le_one_right (factor_nonneg _ _ _ _ _ _) ?_).trans ?_
  · exact Finset.prod_le_one₀ (fun _ _ ↦ factor_nonneg _ _ _ _ _ _)
      (fun _ _ ↦ factor_le_one _ _ _ _ _ _)
  have hw : (1+sign j.2*z)/2 ≤ 1 := by
    cases h : j.2
    · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
      linarith [hz.1]
    · simp only [sign, ite_true, one_mul]
      linarith [hz.2]
  have hq : sign j.2 * ((x i-c)*u) = |x i-c| * u := by
    by_cases hb : c ≤ x i
    · simp [j, sign, hb, abs_of_nonneg (sub_nonneg.mpr hb)]
    · simp [j, sign, hb, abs_of_neg (sub_neg.mpr (lt_of_not_ge hb))]
      ring
  change SG3HalfTrace.side p (sign j.2 * ((x i-c)*u)) _ ≤ _
  rw [hq]
  exact SG3HalfTrace.side_le_power hp (mul_nonneg (abs_nonneg _) hu.le) hw

private theorem freeWidth_bounded {n : ℕ} (x : Fin n → ℝ) {p ε : ℝ}
    (hp : 0 < p) (hx : ∃ i j, x i ≠ x j) (hε : 0 < ε) :
    ∃ B > 0, ∀ u ≥ B, ∀ c z : ℝ, z ∈ Icc (-1 : ℝ) 1 → height x p (c,u,z) < ε := by
  obtain ⟨d, hd, hsep⟩ := SG3Localization.separated_observation hx
  let G := Gamma (1+1/p)
  let N := (n : ℝ)
  have hG : 0 < G := Gamma_pos_of_pos (by positivity)
  have ht : Tendsto (fun u : ℝ ↦ exp (N*log u + -(N*log G) - (d*u)^p)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (SG3Localization.log_peak_sub_power hd hp)
  obtain ⟨B₀, hB₀⟩ := eventually_atTop.mp (ht.eventually (gt_mem_nhds hε))
  refine ⟨max 1 B₀, zero_lt_one.trans_le (le_max_left _ _), ?_⟩
  intro u hu c z hz
  have hu₀ : 0 < u := zero_lt_one.trans_le ((le_max_left _ _).trans hu)
  obtain ⟨i, hi⟩ := hsep c
  have hle := separated_height_bound x i (c := c) hp hu₀ hz
  have hpow := rpow_le_rpow (mul_nonneg hd.le hu₀.le)
    (mul_le_mul_of_nonneg_right hi hu₀.le) hp.le
  have hpn : (u/G)^n = exp (N*log u + -(N*log G)) := by
    conv_rhs =>
      rw [← sub_eq_add_neg, ← mul_sub, ← log_div hu₀.ne' hG.ne', ← log_pow,
        exp_log (pow_pos (div_pos hu₀ hG) n)]
  calc
    _ ≤ (u/G)^n * exp (-((d*u)^p)) := hle.trans
      (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg hpow))
        (pow_nonneg (div_pos hu₀ hG).le _))
    _ = _ := by rw [hpn, ← exp_add, sub_eq_add_neg]
    _ < ε := hB₀ u ((le_max_right _ _).trans hu)

/-- Constant data allow unbounded likelihood by collapse at their atom. -/
theorem collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p c : ℝ}
    (hp : 0 < p) (hx : ∀ i, x i = c) :
    Tendsto (fun u ↦ height x p (c,u,0)) atTop atTop := by
  have hg := Gamma_pos_of_pos (show 0 < 1+1/p by positivity)
  have ht : Tendsto (fun u : ℝ ↦ u / Gamma (1+1/p)) atTop atTop := by
    simpa only [div_eq_mul_inv, mul_comm, id_eq] using
      tendsto_id.const_mul_atTop (inv_pos.mpr hg)
  have hm := (tendsto_rpow_atTop (show 0 < (n : ℝ) by exact_mod_cast hn)).comp ht
  apply hm.congr
  intro u
  simp [rpow_natCast, height, factor, hx, SG3HalfTrace.side_eq_one hp
    (r := 0) le_rfl]

private theorem reflect {n : ℕ} (x : Fin n → ℝ) (p c u z : ℝ) :
    height (fun i ↦ -x i) p (-c,u,-z) = height x p (c,u,z) := by
  unfold height
  congr 1
  rw [Fintype.prod_prod_type, Fintype.prod_prod_type]
  apply Finset.prod_congr rfl
  intro i _
  rw [Fintype.prod_bool, Fintype.prod_bool]
  unfold factor
  rw [show (-x i - -c)*u = -((x i-c)*u) by ring]
  simp only [sign, Bool.false_eq_true, reduceIte, one_mul, neg_one_mul, neg_neg]
  rw [mul_comm]

private theorem right_zero {n : ℕ} (x : Fin n → ℝ) {p c u : ℝ}
    (hu : 0 < u) (i : Fin n) (hi : x i < c) : height x p (c,u,1) = 0 := by
  unfold height
  apply mul_eq_zero_of_right
  apply Finset.prod_eq_zero (Finset.mem_univ (i,false))
  have hs : 0 < -((x i - c)*u) := neg_pos.mpr (mul_neg_of_neg_of_pos (sub_neg.mpr hi) hu)
  simp [factor, sign, SG3HalfTrace.side, hs]

private theorem right_best {n : ℕ} (x : Fin n → ℝ) {p u : ℝ}
    (hp : 0 < p) (hu : 0 < u) (l : Fin n) (hl : ∀ i, x l ≤ x i)
    (c : ℝ) : height x p (c,u,1) ≤ height x p (x l,u,1) := by
  by_cases hc : c ≤ x l
  · unfold height
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (peak_pos hp hu).le _)
    apply Finset.prod_le_prod₀ (fun _ _ ↦ factor_nonneg _ _ _ _ _ _)
    rintro ⟨i,b⟩ _
    unfold factor
    cases b
    · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
      have h₁ := mul_nonneg (sub_nonneg.mpr (hc.trans (hl i))) hu.le
      have h₂ := mul_nonneg (sub_nonneg.mpr (hl i)) hu.le
      rw [SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr h₁),
        SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr h₂)]
    · simp only [sign, ite_true, one_mul]
      exact SG3HalfTrace.side_antitone hp _
        (mul_le_mul_of_nonneg_right (sub_le_sub_left hc _) hu.le)
  · rw [right_zero x hu l (lt_of_not_ge hc)]
    exact height_nonneg x hp hu _ _

private theorem left_best {n : ℕ} (x : Fin n → ℝ) {p u : ℝ}
    (hp : 0 < p) (hu : 0 < u) (h : Fin n) (hh : ∀ i, x i ≤ x h)
    (c : ℝ) : height x p (c,u,-1) ≤ height x p (x h,u,-1) := by
  rw [← reflect x p c u (-1), ← reflect x p (x h) u (-1)]
  simpa only [neg_neg] using right_best (fun i ↦ -x i) hp hu h
    (fun i ↦ neg_le_neg (hh i)) (-c)

private theorem right_trace {n : ℕ} (x : Fin n → ℝ) {p c u : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hc : ∀ i, c ≤ x i) :
    Tendsto (fun z ↦ height x p (c,u,z)) (𝓝[<] (1 : ℝ)) (𝓝 (height x p (c,u,1))) := by
  unfold height
  apply Tendsto.const_mul
  apply tendsto_finsetProd Finset.univ
  rintro ⟨i,b⟩ _
  unfold factor
  cases b
  · simp only [sign, Bool.false_eq_true, reduceIte, neg_one_mul]
    simp_rw [SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr
      (mul_nonneg (sub_nonneg.mpr (hc i)) hu.le))]
    exact tendsto_const_nhds
  · simp only [sign, ite_true, one_mul]
    let g : ℝ → ℝ := fun z ↦ exp (-((max ((x i-c)*u) 0 / ((1+z)/2)) ^ p))
    have hg : ContinuousAt g 1 := by
      unfold g
      apply continuous_exp.continuousAt.comp
      apply ContinuousAt.neg
      apply ContinuousAt.rpow_const _ (Or.inr hp.le)
      apply ContinuousAt.div continuousAt_const (by fun_prop)
      norm_num
    rw [SG3HalfTrace.side, ite_eq_left (by norm_num : (0 : ℝ) < (1+1)/2)]
    apply (hg.tendsto.mono_left nhdsWithin_le_nhds).congr'
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds (show (-1 : ℝ) < 1 by norm_num))]
      with z hz
    have hz' : 0 < (1+z)/2 := by have hh : -1 < z := hz; linarith
    simp [g, SG3HalfTrace.side, hz']

private theorem left_trace {n : ℕ} (x : Fin n → ℝ) {p c u : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hc : ∀ i, x i ≤ c) :
    Tendsto (fun z ↦ height x p (c,u,z)) (𝓝[>] (-1 : ℝ)) (𝓝 (height x p (c,u,-1))) := by
  have h := (right_trace (fun i ↦ -x i) hp hu (fun i ↦ neg_le_neg (hc i))).comp
    (tendsto_neg_nhdsGT_neg (a := (1 : ℝ)))
  rw [show height (fun i ↦ -x i) p (-c,u,1) = height x p (c,u,-1) by
    simpa only [neg_neg] using reflect x p c u (-1)] at h
  exact h.congr fun z ↦ reflect x p c u z

private theorem closed_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {p : ℝ} (hp : 0 < p) (hne : ∃ i j, x i ≠ x j)
    {l h : Fin n} (hx : ∀ i, x i ∈ Icc (x l) (x h)) :
    let C := (univ : Set ℝ) ×ˢ Ici (0 : ℝ) ×ˢ Icc (-1 : ℝ) 1
    ∃ m ∈ C, IsMaxOn (height x p) C m ∧ 0 < m.2.1 ∧ 0 < height x p m := by
  intro C
  let y : ℝ × ℝ × ℝ := (x l,1,0)
  have hy₀ : 0 < height x p y := height_pos x hp one_pos (by norm_num) _
  obtain ⟨B, hB, ht⟩ := freeWidth_bounded x hp hne hy₀
  have hyB : y.2.1 ≤ B := by
    by_contra! hh
    exact (lt_irrefl _ (ht _ hh.le y.1 y.2.2 (by norm_num)))
  let K := Icc (x l) (x h) ×ˢ Icc 0 B ×ˢ Icc (-1 : ℝ) 1
  have hyK : y ∈ K := ⟨hx l, ⟨by norm_num [y],hyB⟩, by norm_num [y]⟩
  have hsub : K ⊆ (univ : Set ℝ) ×ˢ Ici 0 ×ˢ univ := fun _ hz ↦
    ⟨mem_univ _, hz.2.1.1, mem_univ _⟩
  obtain ⟨m, hm, hmax⟩ := UpperSemicontinuousOn.exists_isMaxOn
    ⟨y,hyK⟩ (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
    ((height_usc x hp).mono hsub)
  have hm₀ : 0 < height x p m := hy₀.trans_le (hmax hyK)
  have hm₁ : 0 < m.2.1 := by
    by_contra! h
    have he : m = (m.1,0,m.2.2) := Prod.ext rfl
      (Prod.ext (le_antisymm h hm.2.1.1) rfl)
    rw [he, height_at_zero hn] at hm₀
    exact lt_irrefl _ hm₀
  refine ⟨m, ⟨mem_univ _, hm.2.1.1, hm.2.2⟩, ?_, hm₁, hm₀⟩
  intro a ha
  have hc : min (x h) (max (x l) a.1) ∈ Icc (x l) (x h) :=
    ⟨le_min (hx l).2 (le_max_left _ _), min_le_left _ _⟩
  rcases ha.2.1.eq_or_lt with hu | hu
  · have he : a = (a.1,0,a.2.2) := Prod.ext rfl (Prod.ext hu.symm rfl)
    change height x p a ≤ height x p m
    rw [he, height_at_zero hn]
    exact hm₀.le
  · by_cases hB' : a.2.1 ≤ B
    · exact (clamp_height x hp hu hx).trans (hmax (show
        (min (x h) (max (x l) a.1),a.2.1,a.2.2) ∈ K from ⟨hc,⟨hu.le,hB'⟩,ha.2.2⟩))
    · exact (ht _ (le_of_lt (lt_of_not_ge hB')) a.1 a.2.2 ha.2.2).le.trans (hmax hyK)

/-- For positive held shape, a constant sample collapses. On every
nonconstant sample attainment is equivalent to a finite witness reaching
all widths of both half orientations at the optimized sample endpoints. -/
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let F := height x p
      let E := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
      ((∃ y ∈ E, IsMaxOn F E y) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ y ∈ E,
          ∀ u > 0, F (x l,u,1) ≤ F y ∧ F (x h,u,-1) ≤ F y) ∧
      ((∀ i, x i = x l) → Tendsto (fun u ↦ F (x l,u,0)) atTop atTop) := by
  let i : Fin n := ⟨0, hn⟩
  obtain ⟨l, _, hl⟩ := Finset.exists_min_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  obtain ⟨h, _, hh⟩ := Finset.exists_max_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  have hx (j : Fin n) : x j ∈ Icc (x l) (x h) :=
    ⟨hl j (Finset.mem_univ _), hh j (Finset.mem_univ _)⟩
  refine ⟨l, h, hx, ?_⟩
  intro F E
  refine ⟨⟨?_, ?_⟩, fun he ↦ collapse hn hp he⟩
  · rintro ⟨y, hy, hm⟩
    refine ⟨?_,y,hy,fun u hu ↦ ⟨?_, ?_⟩⟩
    · by_contra! hzero
      obtain ⟨a, ha, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
        ((collapse hn hp (fun j ↦ hzero j l)).eventually (eventually_gt_atTop (F y)))).exists
      exact hgt.not_ge (hm (show (x l,a,0) ∈ E from ⟨mem_univ _, ha, by norm_num⟩))
    · apply le_of_tendsto (right_trace x hp hu (fun j ↦ (hx j).1))
      filter_upwards [Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num)] with z hz
      exact hm (show (x l,u,z) ∈ E from ⟨mem_univ _, hu, hz⟩)
    · apply le_of_tendsto (left_trace x hp hu (fun j ↦ (hx j).2))
      filter_upwards [Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num)] with z hz
      exact hm (show (x h,u,z) ∈ E from ⟨mem_univ _, hu, hz⟩)
  · rintro ⟨hne,y,hy,hfaces⟩
    obtain ⟨m, hm, hmax, hmu, _⟩ := closed_max hn x hp hne hx
    have hall {a} (ha : a ∈ E) : F a ≤ F m := hmax
      ⟨mem_univ _,ha.2.1.le,Ioo_subset_Icc_self ha.2.2⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hm.2.2 with he | he | he
    · have he' : m = (m.1,m.2.1,-1) := Prod.ext rfl (Prod.ext rfl he)
      have hle : F m ≤ F (x h,m.2.1,-1) := by
        change height x p m ≤ _
        rw [he']
        exact left_best x hp hmu h (fun j ↦ (hx j).2) m.1
      exact ⟨y,hy,fun _ ha ↦ (hall ha).trans (hle.trans (hfaces _ hmu).2)⟩
    · have he' : m = (m.1,m.2.1,1) := Prod.ext rfl (Prod.ext rfl he)
      have hle : F m ≤ F (x l,m.2.1,1) := by
        change height x p m ≤ _
        rw [he']
        exact right_best x hp hmu l (fun j ↦ (hx j).1) m.1
      exact ⟨y,hy,fun _ ha ↦ (hall ha).trans (hle.trans (hfaces _ hmu).1)⟩
    · exact ⟨m, ⟨mem_univ _,hmu,he⟩, fun _ ha ↦ hall ha⟩

/-- On a nonconstant sample, nonattainment selects a half envelope,
optimized over positive width at its extreme. On constants the joint
likelihood instead diverges along scale collapse. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let F := height x p
      let E := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
      (¬ ∃ y ∈ E, IsMaxOn F E y) →
      ((∀ i, x i = x l) ∧ Tendsto (fun u ↦ F (x l,u,0)) atTop atTop) ∨
      ((∃ i j, x i ≠ x j) ∧
        let M := sSup (F '' E)
        (0 < M ∧ (∃ u > 0, F (x h,u,-1) = M ∨ F (x l,u,1) = M)) ∧
        ∀ (y : ℕ → ℝ × ℝ × ℝ) (b : ℝ × ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          0 < b.2.1 ∧ (b.2.2 = -1 ∨ b.2.2 = 1) ∧ F b = M) := by
  obtain ⟨l,h,hx,_⟩ := criterion hn x hp
  refine ⟨l,h,hx,?_⟩
  intro F E hno
  by_cases hne : ∃ i j, x i ≠ x j
  · right
    refine ⟨hne,?_⟩
    obtain ⟨m, hm, hmax, hmu, hm₀⟩ := closed_max hn x hp hne hx
    let C := (univ : Set ℝ) ×ˢ Ici (0 : ℝ) ×ˢ Icc (-1 : ℝ) 1
    have hsub : E ⊆ C := fun _ h ↦ ⟨mem_univ _,h.2.1.le,Ioo_subset_Icc_self h.2.2⟩
    have hupper : F m ∈ upperBounds (F '' E) := by
      rintro _ ⟨y, hy, rfl⟩
      exact hmax (hsub hy)
    have hB : BddAbove (F '' E) := ⟨F m,hupper⟩
    let M := sSup (F '' E)
    have hle : M ≤ F m := csSup_le
      ⟨F (0,1,0), mem_image_of_mem F ⟨mem_univ _,one_pos,by norm_num⟩⟩ hupper
    have hwin : F (x h,m.2.1,-1) = F m ∨ F (x l,m.2.1,1) = F m := by
      rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hm.2.2 with he | he | he
      · left
        refine le_antisymm (hmax ⟨mem_univ _,hmu.le,by norm_num⟩) ?_
        change height x p m ≤ _
        rw [show m = (m.1,m.2.1,-1) from Prod.ext rfl (Prod.ext rfl he)]
        exact left_best x hp hmu h (fun j ↦ (hx j).2) _
      · right
        refine le_antisymm (hmax ⟨mem_univ _,hmu.le,by norm_num⟩) ?_
        change height x p m ≤ _
        rw [show m = (m.1,m.2.1,1) from Prod.ext rfl (Prod.ext rfl he)]
        exact right_best x hp hmu l (fun j ↦ (hx j).1) _
      · exact (hno ⟨m, ⟨mem_univ _,hmu,he⟩,fun _ hy ↦ hmax (hsub hy)⟩).elim
    have hEq : F m = M := by
      apply le_antisymm _ hle
      rcases hwin with he | he
      · rw [← he]
        apply le_of_tendsto (left_trace x hp hmu (fun j ↦ (hx j).2))
        filter_upwards [Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num)] with z hz
        exact le_csSup hB (mem_image_of_mem F ⟨mem_univ _,hmu,hz⟩)
      · rw [← he]
        apply le_of_tendsto (right_trace x hp hmu (fun j ↦ (hx j).1))
        filter_upwards [Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num)] with z hz
        exact le_csSup hB (mem_image_of_mem F ⟨mem_univ _,hmu,hz⟩)
    have hM₀ : 0 < M := hEq ▸ hm₀
    have hmain : 0 < M ∧ (∃ u > 0, F (x h,u,-1) = M ∨ F (x l,u,1) = M) :=
      ⟨hM₀,m.2.1,hmu,hwin.imp (·.trans hEq) (·.trans hEq)⟩
    refine ⟨hmain,?_⟩
    intro y b hy ht hv
    have hyC := hy.mono (fun _ h ↦ hsub h)
    have hb := (isClosed_univ.prod (isClosed_Ici.prod isClosed_Icc) : IsClosed C).mem_of_tendsto
      ht hyC
    have htw : Tendsto y atTop (𝓝[C] b) := tendsto_inf.mpr ⟨ht,tendsto_principal.mpr hyC⟩
    have hval : M ≤ F b := by
      by_contra! h
      have hu := upperSemicontinuousWithinAt_iff.mp ((height_usc x hp).mono
        (fun _ (h : _ ∈ C) ↦ ⟨mem_univ _,h.2.1,mem_univ _⟩) b hb)
      obtain ⟨t, ht₁, ht₂⟩ := exists_between h
      exact ht₂.not_ge (le_of_tendsto hv ((htw.eventually (hu t ht₁)).mono fun _ hi ↦ hi.le))
    have hMb : F b = M := le_antisymm ((hmax hb).trans_eq hEq) hval
    have hb₁ : 0 < b.2.1 := by
      by_contra! h
      have he : b = (b.1,0,b.2.2) := Prod.ext rfl (Prod.ext (le_antisymm h hb.2.1) rfl)
      have he' : F b = 0 := (congrArg F he).trans (height_at_zero hn x p _ _)
      exact hM₀.not_ge (he' ▸ hval)
    refine ⟨hb₁, ?_, hMb⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hb.2.2 with he | he | he
    · exact Or.inl he
    · exact Or.inr he
    · exact (hno ⟨b, ⟨mem_univ _,hb₁,he⟩,fun _ hy ↦ (hmax (hsub hy)).trans
        (hEq.le.trans hval)⟩).elim
  · have hzero : ∀ i, x i = x l := fun i ↦ not_ne_iff.mp (fun h ↦ hne ⟨i,l,h⟩)
    exact Or.inl ⟨hzero,collapse hn hp hzero⟩

/-- For nonconstant samples every positive superlevel lies in a compact
join, inverse-width and closed-skew box. -/
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p ε : ℝ}
    (hp : 0 < p) (hx : ∃ i j, x i ≠ x j) (hε : 0 < ε) :
    ∃ C δ B : ℝ, 0 < δ ∧ ∀ c u z : ℝ, 0 < u → z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ height x p (c,u,z) → (c,u,z) ∈ Icc (-C) C ×ˢ Icc δ B ×ˢ Icc (-1) 1 := by
  let i : Fin n := ⟨0,hn⟩
  let G := Gamma (1+1/p)
  have hG : 0 < G := Gamma_pos_of_pos (by positivity)
  obtain ⟨δ,hδ,hδ'⟩ := SG3Localization.inverse_width_lower hn (g := G) hε
  obtain ⟨B,hB,hupper⟩ := freeWidth_bounded x hp hx hε
  have hscale : Tendsto (fun r : ℝ ↦ δ*r) atTop atTop := tendsto_id.const_mul_atTop hδ
  have hdec : Tendsto (fun r : ℝ ↦ (B/G)^n * exp (-((δ*r)^p))) atTop (𝓝 0) := by
    simpa only [Function.comp_def, mul_zero] using
      (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
        ((tendsto_rpow_atTop hp).comp hscale))).const_mul ((B/G)^n)
  obtain ⟨T,hT⟩ := eventually_atTop.mp (hdec.eventually (gt_mem_nhds hε))
  let C := max 0 T + |x i| + 1
  refine ⟨C,δ,B,hδ,?_⟩
  intro c u z hu hz h
  have hB' : u ≤ B := by
    by_contra! h'
    exact (hupper u h'.le c z hz).not_ge h
  have hcap : height x p (c,u,z) ≤ (u/G)^n := by
    unfold height
    conv_rhs => rw [← mul_one ((u/G)^n)]
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (div_pos hu hG).le _)
    exact Finset.prod_le_one₀ (fun _ _ ↦ factor_nonneg _ _ _ _ _ _)
      (fun _ _ ↦ factor_le_one _ _ _ _ _ _)
  have hδu : δ ≤ u := hδ' u hu.le (h.trans hcap)
  have hC : |c| ≤ C := by
    by_contra! hC'
    have htri := abs_sub_le c (x i) 0
    rw [sub_zero,sub_zero,abs_sub_comm c (x i)] at htri
    have hT' : T ≤ |x i-c| := by unfold C at hC'; linarith [le_max_right 0 T]
    have hP : (u/G)^n ≤ (B/G)^n :=
      pow_le_pow_left₀ (div_pos hu hG).le (div_le_div_of_nonneg_right hB' hG.le) _
    have hpow := rpow_le_rpow (mul_nonneg (abs_nonneg (x i-c)) hδ.le)
      (mul_le_mul_of_nonneg_left hδu (abs_nonneg (x i-c))) hp.le
    have hsep := separated_height_bound x i (c := c) hp hu hz
    have hle := hsep.trans (mul_le_mul hP (exp_le_exp.mpr (neg_le_neg hpow))
      (exp_pos _).le (pow_nonneg (div_pos hB hG).le _))
    rw [mul_comm |x i-c| δ] at hle
    exact (hT _ hT').not_ge (h.trans hle)
  exact ⟨abs_le.mp hC,⟨hδu,hB'⟩,hz⟩

end UnivariateML.SG3FixedShape

end
