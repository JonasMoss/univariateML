module

public import UnivariateML.Family.TwoPieceSGED
public import UnivariateML.Generic.SG3HalfTrace
public import UnivariateML.Generic.SG3Localization

/-!
# Fixed-shape envelopes with held mean

The inverse total width is the scale coordinate. A half trace is recovered
with fixed join by scaling inverse width and signed skew together.

-/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.SG3MeanShape

private noncomputable def residual (x μ p u z : ℝ) : ℝ :=
  (x - μ) * u + TwoPieceSGED.halfMoment p * z

/-- Likelihood at held mean and shape with inverse width and signed skew,
including its zero-loss half contacts. -/
@[no_expose] noncomputable def height {n : ℕ} (x : Fin n → ℝ) (μ p : ℝ) (uz : ℝ × ℝ) : ℝ :=
  (uz.1 / Gamma (1 + 1/p)) ^ n *
    ∏ i : Fin n × Bool, SG3HalfTrace.side p
      ((if i.2 then 1 else -1) * residual (x i.1) μ p uz.1 uz.2)
      ((1 + (if i.2 then 1 else -1) * uz.2) / 2)

/-- The joint zero-loss half envelope is upper semicontinuous on each
nonnegative inverse-width region. -/
theorem height_usc {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    UpperSemicontinuousOn (height x μ p) (Ici 0 ×ˢ (univ : Set ℝ)) := by
  unfold height
  apply SG3HalfTrace.upperSemicontinuousOn_product hp
  · fun_prop
  · intro u hu
    exact pow_nonneg (div_nonneg hu.1 (Gamma_pos_of_pos (by positivity)).le) _
  · intro i
    unfold residual
    fun_prop
  · intro i
    fun_prop

/-- The all-zero-residual sample has likelihood unbounded along symmetric
scale collapse, for any fixed positive shape. -/
theorem collapse {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {μ p : ℝ}
    (hp : 0 < p) (hx : ∀ i, x i = μ) :
    Tendsto (fun u ↦ height x μ p (u,0)) atTop atTop := by
  have hg := Gamma_pos_of_pos (show 0 < 1 + 1/p by positivity)
  have h : Tendsto (fun u : ℝ ↦ u / Gamma (1 + 1/p)) atTop atTop := by
    simpa only [div_eq_mul_inv, mul_comm, id_eq] using
      tendsto_id.const_mul_atTop (inv_pos.mpr hg)
  have he (u : ℝ) : height x μ p (u,0) = (u / Gamma (1+1/p)) ^ n := by
    unfold height residual
    simp [hx, SG3HalfTrace.side_eq_one hp (r := 0) le_rfl]
  have hm := (tendsto_rpow_atTop (show 0 < (n : ℝ) by exact_mod_cast hn)).comp h
  exact hm.congr fun u ↦ by simpa only [Function.comp_def, rpow_natCast] using (he u).symm

/-- At a supported right half point, the path `u(z)=zu₀` keeps the join
fixed and makes every thin-side contribution exactly one. -/
theorem right_half_path {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u₀ : ℝ}
    (hp : 0 < p) (hs : ∀ i, 0 ≤ (x i-μ)*u₀ + TwoPieceSGED.halfMoment p) :
    Tendsto (fun z ↦ height x μ p (z*u₀,z)) (𝓝[<] 1) (𝓝 (height x μ p (u₀,1))) := by
  unfold height
  have hG : Continuous (fun z : ℝ ↦ z*u₀ / Gamma (1+1/p)) := by fun_prop
  have hnG := hG.continuousAt (x := (1 : ℝ)) |>.tendsto.mono_left
    (nhdsWithin_le_nhds (s := Iio (1 : ℝ)))
  rw [one_mul] at hnG
  apply (hnG.pow n).mul
  apply tendsto_finsetProd Finset.univ
  rintro ⟨i, b⟩ _
  let r := (x i-μ)*u₀ + TwoPieceSGED.halfMoment p
  have hr : 0 ≤ r := hs i
  have hres (z : ℝ) : residual (x i) μ p (z*u₀) z = z*r := by unfold r residual; ring
  have hres₁ : residual (x i) μ p u₀ 1 = r := by unfold r residual; ring
  dsimp only
  simp only [hres, hres₁]
  have hz : ∀ᶠ z in 𝓝[<] (1 : ℝ), 0 < z :=
    mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds zero_lt_one)
  cases b
  · simp only [Bool.false_eq_true, reduceIte, neg_one_mul]
    rw [SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr hr)]
    apply tendsto_const_nhds.congr'
    filter_upwards [hz] with z hz
    exact (SG3HalfTrace.side_eq_one hp (neg_nonpos.mpr (mul_nonneg hz.le hr))).symm
  · simp only [ite_true, one_mul]
    let g : ℝ → ℝ := fun z ↦ exp (-((max (z*r) 0 / ((1+z)/2)) ^ p))
    have hg : ContinuousAt g 1 := by
      unfold g
      apply continuous_exp.continuousAt.comp
      apply ContinuousAt.neg
      apply ContinuousAt.rpow_const _ (Or.inr hp.le)
      apply ContinuousAt.div (by fun_prop) (by fun_prop)
      norm_num
    rw [SG3HalfTrace.side, ite_eq_left (by norm_num : (0 : ℝ) < (1+1)/2)]
    have hval : g 1 = exp (-((max r 0 / ((1+1)/2)) ^ p)) := by simp [g]
    rw [← hval]
    apply (hg.tendsto.mono_left nhdsWithin_le_nhds).congr'
    filter_upwards [hz] with z hz
    have hz' : 0 < (1+z)/2 := by positivity
    simp [g, SG3HalfTrace.side, hz']

/-- Any nonzero residual to the held mean rules out joint scale collapse
uniformly over signed skew, even near its two endpoints. -/
theorem collapse_excluded {n : ℕ} {x : Fin n → ℝ} {μ p : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) {u z : ℕ → ℝ}
    (hu : Tendsto u atTop atTop) (hz : ∀ᶠ j in atTop, z j ∈ Icc (-1 : ℝ) 1) :
    Tendsto (fun j ↦ height x μ p (u j, z j)) atTop (𝓝 0) := by
  obtain ⟨i, hi⟩ := hx
  let k := TwoPieceSGED.halfMoment p
  let d := |x i - μ| / 2
  let G := Gamma (1 + 1/p)
  have hk : 0 < k := by
    unfold k TwoPieceSGED.halfMoment
    exact div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  have hd : 0 < d := div_pos (abs_pos.mpr (sub_ne_zero.mpr hi)) (by norm_num)
  have hG : 0 < G := Gamma_pos_of_pos (by positivity)
  let N := (n : ℝ)
  have ht : Tendsto (fun j ↦ exp (N * log (u j) - N * log G - (d * u j) ^ p))
      atTop (𝓝 0) := by
    simpa only [sub_eq_add_neg, Function.comp_def] using
      tendsto_exp_atBot.comp ((SG3Localization.log_peak_sub_power
        (N := N) (C := -(N * log G)) hd hp).comp hu)
  have hu' := hu.eventually (eventually_gt_atTop (max 0 (k/d)))
  apply squeeze_zero' _ _ ht
  · filter_upwards [hu'] with j hj
    have hj₀ : 0 < u j := (le_max_left _ _).trans_lt hj
    unfold height
    exact mul_nonneg (pow_nonneg (div_nonneg hj₀.le hG.le) _)
      (Finset.prod_nonneg fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
  · filter_upwards [hu', hz] with j hj hsz
    let U := u j
    let Z := z j
    have hU : 0 < U := (le_max_left _ _).trans_lt hj
    have hlarge : k ≤ d * U := by
      have h := (div_lt_iff₀ hd).mp ((le_max_right _ _).trans_lt hj)
      simpa only [mul_comm] using h.le
    let q := residual (x i) μ p U Z
    have hq : d*U ≤ |q| := by
      have hZ := abs_le.mpr hsz
      have htri := abs_sub_le q 0 (k * Z)
      have he : q - k * Z = (x i-μ)*U := by unfold q residual k; ring
      rw [sub_zero, zero_sub, he, abs_neg, abs_mul, abs_mul, abs_of_pos hU, abs_of_pos hk] at htri
      have hh := mul_le_mul_of_nonneg_left hZ hk.le
      change k * |Z| ≤ k * 1 at hh
      unfold d at hlarge ⊢
      linarith
    let b : Fin n × Bool := (i, decide (0 ≤ q))
    let f : Fin n × Bool → ℝ := fun a ↦ SG3HalfTrace.side p
      ((if a.2 then 1 else -1) * residual (x a.1) μ p U Z)
      ((1 + (if a.2 then 1 else -1) * Z) / 2)
    have hprod : (∏ a, f a) ≤ f b := by
      rw [← Finset.mul_prod_erase Finset.univ f (Finset.mem_univ b)]
      exact mul_le_of_le_one_right (SG3HalfTrace.side_nonneg _ _ _)
        (Finset.prod_le_one₀ (fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
          (fun _ _ ↦ SG3HalfTrace.side_le_one _ _ _))
    have hf : f b ≤ exp (-((d*U)^p)) := by
      let w := (1 + (if b.2 then 1 else -1) * Z) / 2
      have hw : w ≤ 1 := by
        unfold w
        split
        · simp only [one_mul]; linarith [hsz.2]
        · simp only [neg_one_mul]; linarith [hsz.1]
      have he : (if b.2 then 1 else -1) * q = |q| := by
        by_cases h : 0 ≤ q
        · simp [b, h, abs_of_nonneg h]
        · simp [b, h, abs_of_neg (lt_of_not_ge h)]
      change SG3HalfTrace.side p ((if b.2 then 1 else -1) * q) w ≤ _
      rw [he]
      exact (SG3HalfTrace.side_le_power hp (abs_nonneg q) hw).trans
        (exp_le_exp.mpr (neg_le_neg (rpow_le_rpow (by positivity) hq hp.le)))
    have hnorm : (U / G) ^ n = exp (N * log U - N * log G) := by
      conv_rhs =>
        rw [← mul_sub, ← log_div hU.ne' hG.ne', ← log_pow,
          exp_log (pow_pos (div_pos hU hG) n)]
    change (U/G)^n * (∏ a, f a) ≤ exp (N*log U - N*log G - (d*U)^p)
    rw [exp_sub, ← hnorm]
    conv_rhs => rw [div_eq_mul_inv, ← exp_neg]
    exact mul_le_mul_of_nonneg_left (hprod.trans hf) (pow_nonneg (div_pos hU hG).le _)

private theorem height_reflect {n : ℕ} (x : Fin n → ℝ) (μ p u z : ℝ) :
    height (fun i ↦ -x i) (-μ) p (u,-z) = height x μ p (u,z) := by
  unfold height
  congr 1
  rw [Fintype.prod_prod_type, Fintype.prod_prod_type]
  apply Finset.prod_congr rfl
  intro i _
  rw [Fintype.prod_bool, Fintype.prod_bool]
  have h (m : ℝ) : residual (-x i) (-μ) p u (-m) = -residual (x i) μ p u m := by
    unfold residual
    ring
  simp only [Bool.false_eq_true, reduceIte, one_mul, neg_one_mul, neg_neg, h]
  rw [mul_comm]

private theorem height_nonneg {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u : ℝ} (z : ℝ)
    (hp : 0 < p) (hu : 0 ≤ u) : 0 ≤ height x μ p (u,z) := by
  unfold height
  exact mul_nonneg (pow_nonneg (div_nonneg hu (Gamma_pos_of_pos (by positivity)).le) _)
    (Finset.prod_nonneg fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)

private theorem height_pos {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u z : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hz : z ∈ Ioo (-1 : ℝ) 1) : 0 < height x μ p (u,z) := by
  unfold height
  apply mul_pos (pow_pos (div_pos hu (Gamma_pos_of_pos (by positivity))) _)
  apply Finset.prod_pos
  rintro ⟨_, b⟩ _
  have hw : (0 : ℝ) < (1 + (if b then 1 else -1) * z) / 2 := by
    cases b
    · simp only [Bool.false_eq_true, reduceIte, neg_one_mul]; linarith [hz.2]
    · simp only [ite_true, one_mul]; linarith [hz.1]
  rw [SG3HalfTrace.side, ite_eq_left hw]
  exact exp_pos _

private theorem right_half_le_of_finite_upper {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u M : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hM : ∀ a > 0, ∀ z ∈ Ioo (-1 : ℝ) 1, height x μ p (a,z) ≤ M) :
    height x μ p (u,1) ≤ M := by
  by_cases hs : ∀ i, 0 ≤ (x i-μ)*u + TwoPieceSGED.halfMoment p
  · apply le_of_tendsto (right_half_path x μ hp hs)
    filter_upwards [Ioo_mem_nhdsLT (show (0 : ℝ) < 1 by norm_num)] with z hz
    exact hM (z*u) (mul_pos hz.1 hu) z ⟨(by norm_num : (-1 : ℝ) < 0).trans hz.1, hz.2⟩
  · push Not at hs
    obtain ⟨i, hi⟩ := hs
    have hzero : height x μ p (u,1) = 0 := by
      unfold height
      apply mul_eq_zero_of_right
      apply Finset.prod_eq_zero (Finset.mem_univ (i, false))
      simp [SG3HalfTrace.side, residual]
      linarith
    rw [hzero]
    exact (height_nonneg x μ 0 hp zero_le_one).trans (hM 1 one_pos 0 (by norm_num))

private theorem left_half_le_of_finite_upper {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p u M : ℝ}
    (hp : 0 < p) (hu : 0 < u) (hM : ∀ a > 0, ∀ z ∈ Ioo (-1 : ℝ) 1, height x μ p (a,z) ≤ M) :
    height x μ p (u,-1) ≤ M := by
  rw [← height_reflect x μ p u (-1), neg_neg]
  apply right_half_le_of_finite_upper (fun i ↦ -x i) (-μ) hp hu
  intro a ha z hz
  rw [show z = - -z by simp, height_reflect x μ p a (-z)]
  exact hM a ha (-z) ⟨by linarith [hz.2], by linarith [hz.1]⟩

private theorem superlevel_inverseWidth_bounded {n : ℕ} {x : Fin n → ℝ} {μ p y : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) (hy : 0 < y) :
    ∃ B > 0, ∀ u ≥ B, ∀ z ∈ Icc (-1 : ℝ) 1, height x μ p (u,z) < y := by
  by_contra! h
  have he (j : ℕ) := h (j+1) (by positivity)
  choose u hu z hz hf using he
  have ht : Tendsto u atTop atTop := tendsto_atTop_mono (fun j ↦
    le_trans (by simp : (j : ℝ) ≤ (j : ℝ)+1) (hu j)) tendsto_natCast_atTop_atTop
  exact hy.not_ge (ge_of_tendsto (collapse_excluded hp hx ht (Eventually.of_forall hz))
    (Eventually.of_forall hf))

private theorem zero_inverseWidth {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ p z : ℝ) :
    height x μ p (0,z) = 0 := by
  unfold height
  simp [zero_pow hn.ne']

private theorem closed_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) :
    let C := Ici (0 : ℝ) ×ˢ Icc (-1 : ℝ) 1
    ∃ m ∈ C, IsMaxOn (height x μ p) C m ∧ 0 < m.1 ∧ 0 < height x μ p m := by
  intro C
  let F := height x μ p
  let y : ℝ × ℝ := (1,0)
  have hy₀ : 0 < F y := height_pos x μ hp one_pos (by norm_num)
  obtain ⟨B, hB, ht⟩ := superlevel_inverseWidth_bounded hp hx hy₀
  have hyB : y.1 ≤ B := by
    by_contra! h
    exact (lt_irrefl _ (ht y.1 h.le y.2 (by norm_num)))
  let K : Set (ℝ × ℝ) := Icc 0 B ×ˢ Icc (-1 : ℝ) 1
  have hyK : y ∈ K := ⟨⟨by norm_num [y], hyB⟩, by norm_num [y]⟩
  have hsub : K ⊆ Ici (0 : ℝ) ×ˢ (univ : Set ℝ) := fun z hz ↦ ⟨hz.1.1, mem_univ _⟩
  obtain ⟨m, hm, hmax⟩ := UpperSemicontinuousOn.exists_isMaxOn ⟨y,hyK⟩
    (isCompact_Icc.prod isCompact_Icc) ((height_usc x μ hp).mono hsub)
  have hm₀ : 0 < F m := hy₀.trans_le (hmax hyK)
  have hm₁ : 0 < m.1 := by
    by_contra! h
    have he : m = (0,m.2) := Prod.ext (le_antisymm h hm.1.1) rfl
    change 0 < height x μ p m at hm₀
    rw [he, zero_inverseWidth hn] at hm₀
    exact (lt_irrefl _ hm₀)
  refine ⟨m, ⟨hm.1.1, hm.2⟩, ?_, hm₁, hm₀⟩
  intro a ha
  by_cases h : a.1 ≤ B
  · exact hmax (show a ∈ K from ⟨⟨ha.1,h⟩, ha.2⟩)
  · exact (ht _ (le_of_lt (lt_of_not_ge h)) _ ha.2).le.trans (hmax hyK)

/-- At positive held shape, the held-mean MLE exists exactly when a
nonzero residual is present and a finite witness reaches every feasible
width of both half orientations. -/
theorem attained_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    let F := height x μ p
    let E := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (∃ y ∈ E, IsMaxOn F E y) ↔
      (∃ i, x i ≠ μ) ∧ ∃ y ∈ E, ∀ u > 0, F (u,1) ≤ F y ∧ F (u,-1) ≤ F y := by
  intro F E
  constructor
  · rintro ⟨y, hy, hm⟩
    have hM (a : ℝ) (ha : 0 < a) (z : ℝ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
        F (a,z) ≤ F y := hm ⟨ha,hz⟩
    refine ⟨?_, y, hy, fun a ha ↦
      ⟨right_half_le_of_finite_upper x μ hp ha hM, left_half_le_of_finite_upper x μ hp ha hM⟩⟩
    by_contra! hzero
    obtain ⟨a, ha, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      ((collapse hn hp hzero).eventually (eventually_gt_atTop (F y)))).exists
    exact hgt.not_ge (hM a ha 0 (by norm_num))
  · rintro ⟨hne, y, hy, hb⟩
    obtain ⟨m, hm, hmax, hm₁, _⟩ := closed_max hn x μ hp hne
    have hglobal {a} (ha : a ∈ E) : F a ≤ F m :=
      hmax ⟨ha.1.le, Ioo_subset_Icc_self ha.2⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hm.2 with h | h | h
    · have he : m = (m.1,-1) := Prod.ext rfl h
      exact ⟨y, hy, fun _ ha ↦ (hglobal ha).trans (he.symm ▸ (hb m.1 hm₁).2)⟩
    · have he : m = (m.1,1) := Prod.ext rfl h
      exact ⟨y, hy, fun _ ha ↦ (hglobal ha).trans (he.symm ▸ (hb m.1 hm₁).1)⟩
    · exact ⟨m, ⟨hm₁,h⟩, fun _ ha ↦ hglobal ha⟩

/-- Failure at held mean and positive shape is either collapse on zero
residuals, or a positive supremum at the two half faces. In the latter
case, every convergent maximizing sequence has a winning half limit. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p : ℝ} (hp : 0 < p) :
    let F := height x μ p
    let E := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (¬ ∃ y ∈ E, IsMaxOn F E y) →
      ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u,0)) atTop atTop) ∨
      ((∃ i, x i ≠ μ) ∧
        let M := sSup (F '' E)
        (0 < M ∧ (∃ u > 0, F (u,-1) = M ∨ F (u,1) = M)) ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ j in atTop, y j ∈ E) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          0 < b.1 ∧ (b.2 = -1 ∨ b.2 = 1) ∧ F b = M) := by
  intro F E hno
  by_cases hx : ∃ i, x i ≠ μ
  · right
    refine ⟨hx, ?_⟩
    obtain ⟨m, hm, hmax, hm₁, hm₀⟩ := closed_max hn x μ hp hx
    let C := Ici (0 : ℝ) ×ˢ Icc (-1 : ℝ) 1
    have hsub : E ⊆ C := fun _ h ↦ ⟨h.1.le, Ioo_subset_Icc_self h.2⟩
    have hupper : F m ∈ upperBounds (F '' E) := by
      rintro _ ⟨y, hy, rfl⟩
      exact hmax (hsub hy)
    have hB : BddAbove (F '' E) := ⟨F m, hupper⟩
    let M := sSup (F '' E)
    have hle : M ≤ F m := csSup_le
      ⟨F (1,0), mem_image_of_mem F ⟨one_pos, by norm_num⟩⟩ hupper
    have hM (a : ℝ) (ha : 0 < a) (z : ℝ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
        F (a,z) ≤ M := le_csSup hB (mem_image_of_mem F ⟨ha,hz⟩)
    have hwin : ∃ u > 0, F (u,-1) = F m ∨ F (u,1) = F m := by
      rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hm.2 with he | he | he
      · exact ⟨m.1, hm₁, Or.inl (congrArg F (show m = (m.1,-1) from Prod.ext rfl he)).symm⟩
      · exact ⟨m.1, hm₁, Or.inr (congrArg F (show m = (m.1,1) from Prod.ext rfl he)).symm⟩
      · exact (hno ⟨m, ⟨hm₁,he⟩, fun _ hy ↦ hmax (hsub hy)⟩).elim
    have hEq : F m = M := by
      apply le_antisymm _ hle
      obtain ⟨u, hu, he | he⟩ := hwin
      · rw [← he]
        exact left_half_le_of_finite_upper x μ hp hu hM
      · rw [← he]
        exact right_half_le_of_finite_upper x μ hp hu hM
    have hmain : 0 < M ∧ (∃ u > 0, F (u,-1) = M ∨ F (u,1) = M) := by
      rw [← hEq]
      exact ⟨hm₀, hwin⟩
    refine ⟨hmain, ?_⟩
    intro y b hy ht hv
    have hyC := hy.mono (fun _ h ↦ hsub h)
    have hb := (isClosed_Ici.prod isClosed_Icc : IsClosed C).mem_of_tendsto ht hyC
    have htw : Tendsto y atTop (𝓝[C] b) := tendsto_inf.mpr ⟨ht, tendsto_principal.mpr hyC⟩
    have hval : M ≤ F b := by
      by_contra! h
      have husc := (height_usc x μ hp).mono (fun _ (h : _ ∈ C) ↦ ⟨h.1, mem_univ _⟩)
      have hu := upperSemicontinuousWithinAt_iff.mp (husc b hb)
      obtain ⟨t, ht₁, ht₂⟩ := exists_between h
      have hev := htw.eventually (hu t ht₁)
      exact ht₂.not_ge (le_of_tendsto hv (hev.mono fun _ hi ↦ hi.le))
    have hMb : F b = M := le_antisymm ((hmax hb).trans_eq hEq) hval
    have hb₁ : 0 < b.1 := by
      by_contra! h
      have he : b = (0,b.2) := Prod.ext (le_antisymm h hb.1) rfl
      have he' : F b = 0 := (congrArg F he).trans (zero_inverseWidth hn x μ p _)
      exact (hEq ▸ hm₀ : 0 < M).not_ge (he' ▸ hval)
    refine ⟨hb₁, ?_, hMb⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hb.2 with h | h | h
    · exact Or.inl h
    · exact Or.inr h
    · exact False.elim (hno ⟨b, ⟨hb₁,h⟩,
        fun a ha ↦ (le_csSup hB (mem_image_of_mem F ha)).trans hval⟩)
  · have h : ∀ i, x i = μ := fun i ↦ not_ne_iff.mp (fun hi ↦ hx ⟨i,hi⟩)
    exact Or.inl ⟨h, collapse hn hp h⟩

/-- For nonzero residual data positive superlevels are bounded away
from both scale degenerations, uniformly up to the two skew ends. -/
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {p ε : ℝ}
    (hp : 0 < p) (hx : ∃ i, x i ≠ μ) (hε : 0 < ε) :
    ∃ δ B : ℝ, 0 < δ ∧ ∀ u z : ℝ, 0 < u → z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ height x μ p (u,z) → (u,z) ∈ Icc δ B ×ˢ Icc (-1) 1 := by
  let G := Gamma (1+1/p)
  have hG : 0 < G := Gamma_pos_of_pos (by positivity)
  obtain ⟨δ,hδ,hδ'⟩ := SG3Localization.inverse_width_lower hn (g := G) hε
  obtain ⟨B,hB,hB'⟩ := superlevel_inverseWidth_bounded hp hx hε
  refine ⟨δ,B,hδ,?_⟩
  intro u z hu hz h
  have hcap : height x μ p (u,z) ≤ (u/G)^n := by
    unfold height
    conv_rhs => rw [← mul_one ((u/G)^n)]
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (div_pos hu hG).le _)
    exact Finset.prod_le_one₀ (fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
      (fun _ _ ↦ SG3HalfTrace.side_le_one _ _ _)
  refine ⟨⟨hδ' u hu.le (h.trans hcap),?_⟩,hz⟩
  by_contra! h'
  exact (hB' u h'.le z hz).not_ge h

end UnivariateML.SG3MeanShape

end
