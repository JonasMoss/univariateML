module

public import Asymptotics.Families.GenBetaConditionalPowerMLE
import all UnivariateML.Family.GBHeldScaleShape1

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.GenBetaConditionalHeldLowerBounds
noncomputable section

variable {n : ℕ}

def penalty (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  -(∑ i, log (1 - exp (-(a * y i)))) / n

def avg (y : Fin n → ℝ) : ℝ := (∑ i, y i) / n

def objective (y : Fin n → ℝ) (p : ℝ) (v : ℝ × ℝ) :=
  log v.2 - p * v.2 * avg y + (1 - v.1) * penalty y v.2 -
    UnivariateML.Beta.logBeta (p, v.1)

theorem logGamma_cont {x : ℝ} (hx : 0 < x) :
    ContinuousAt (fun x ↦ log (Gamma x)) x := by
  apply ContinuousAt.log _ (Gamma_pos_of_pos hx).ne'
  exact (differentiableAt_Gamma (fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m])).continuousAt

theorem logBeta_formula {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    -UnivariateML.Beta.logBeta (p, q) = log (Gamma (p + q)) - log (Gamma q) - log (Gamma p) := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  dsimp
  rw [log_div (mul_ne_zero (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne')
    (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']
  ring

theorem logBeta_bounds {p : ℝ} (hp : 0 < p) : ∃ C : ℝ,
    (∀ q ∈ Ioc (0 : ℝ) 1, -UnivariateML.Beta.logBeta (p, q) ≤ log q + C) ∧
    (∀ q ∈ Ici (1 : ℝ), -UnivariateML.Beta.logBeta (p, q) ≤ p * log q + C) := by
  let f := fun q : ℝ ↦ log (Gamma (p + q)) - log (Gamma (q + 1)) - log (Gamma p)
  let g := fun q : ℝ ↦ log (Gamma (q + p)) - log (Gamma q) - p * log q
  have hf : ContinuousOn f (Icc 0 1) := by
    intro q hq
    have h₁ := (logGamma_cont (add_pos_of_pos_of_nonneg hp hq.1)).comp
      (f := fun q : ℝ ↦ p + q) (continuousAt_const.add continuousAt_id)
    have h₂ := (logGamma_cont (add_pos_of_nonneg_of_pos hq.1 one_pos)).comp
      (f := fun q : ℝ ↦ q + 1) (continuousAt_id.add continuousAt_const)
    exact ((h₁.sub h₂).sub continuousAt_const).continuousWithinAt
  have hg : ContinuousOn g (Ici 1) := by
    intro q hq
    have hq₀ : 0 < q := zero_lt_one.trans_le hq
    have h₁ := (logGamma_cont (add_pos hq₀ hp)).comp
      (f := fun q : ℝ ↦ q + p) (continuousAt_id.add continuousAt_const)
    exact ((h₁.sub (logGamma_cont hq₀)).sub
      (continuousAt_const.mul (continuousAt_log hq₀.ne'))).continuousWithinAt
  obtain ⟨u, _, hu⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (zero_le_one : (0 : ℝ) ≤ 1)) hf
  obtain ⟨Q, hQ⟩ := eventually_atTop.mp
    ((UnivariateML.Endpoint3GammaRatio.log_gamma_ratio p hp).eventually
      (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1)))
  obtain ⟨v, _, hv⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (le_max_left (1 : ℝ) Q)) (hg.mono (fun _ h ↦ h.1))
  refine ⟨max (f u) (max (1 - log (Gamma p)) (g v - log (Gamma p))), ?_, ?_⟩
  · intro q hq
    rw [logBeta_formula hp hq.1]
    have he : f q = log (Gamma (p + q)) - log (Gamma q) - log q - log (Gamma p) := by
      dsimp [f]
      rw [Gamma_add_one hq.1.ne', log_mul hq.1.ne' (Gamma_pos_of_pos hq.1).ne']
      ring
    linarith [show f q ≤ max (f u) (max (1 - log (Gamma p)) (g v - log (Gamma p))) from
      (hu (show q ∈ Icc 0 1 from ⟨hq.1.le, hq.2⟩)).trans (le_max_left _ _)]
  · intro q hq
    rw [logBeta_formula hp (zero_lt_one.trans_le hq)]
    have he : log (Gamma (p + q)) - log (Gamma q) - log (Gamma p) =
        p * log q + (g q - log (Gamma p)) := by dsimp [g]; rw [add_comm p q]; ring
    rw [he]
    apply add_le_add_right
    by_cases hq' : q ≤ max 1 Q
    · exact (sub_le_sub_right (hv (show q ∈ Icc 1 (max 1 Q) from ⟨hq, hq'⟩)) _).trans
        ((le_max_right _ _).trans (le_max_right _ _))
    · have hlt : g q < 1 := hQ q ((le_max_right _ _).trans (le_of_not_ge hq'))
      exact (sub_le_sub_right hlt.le _).trans ((le_max_left _ _).trans (le_max_right _ _))

theorem gap_pos {t : ℝ} (ht : 0 < t) : 0 < 1 - exp (-t) :=
  sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos ht))

theorem point_penalty {t : ℝ} (ht : 0 < t) :
    exp (-t) ≤ -log (1 - exp (-t)) ∧
    -log t ≤ -log (1 - exp (-t)) ∧
    -log (1 - exp (-t)) ≤ t - log t := by
  refine ⟨?_, ?_, ?_⟩
  · linarith [log_le_sub_one_of_pos (gap_pos ht)]
  · exact neg_le_neg (log_le_log (gap_pos ht) (by linarith [add_one_le_exp (-t)]))
  · have h : t * exp (-t) ≤ 1 - exp (-t) := by
      have h := mul_le_mul_of_nonneg_right (add_one_le_exp t) (exp_pos (-t)).le
      rw [← exp_add, add_neg_cancel, exp_zero] at h
      linarith
    have hh := log_le_log (mul_pos ht (exp_pos _)) h
    rw [log_mul ht.ne' (exp_pos _).ne', log_exp] at hh
    linarith

theorem penalty_bounds (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) {a : ℝ} (ha : 0 < a) :
    (∀ j, exp (-(a * y j)) / n ≤ penalty y a) ∧
    -log a - avg (fun i ↦ log (y i)) ≤ penalty y a ∧
    penalty y a ≤ a * avg y - log a - avg (fun i ↦ log (y i)) := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h (i : Fin n) := point_penalty (mul_pos ha (hy i))
  refine ⟨?_, ?_, ?_⟩
  · intro j
    unfold penalty
    rw [← Finset.sum_neg_distrib]
    apply div_le_div_of_nonneg_right _ hN.le
    exact (h j).1.trans (Finset.single_le_sum
      (fun i _ ↦ (exp_pos _).le.trans (h i).1) (Finset.mem_univ j))
  · unfold penalty avg
    apply (le_div_iff₀ hN).mpr
    rw [← Finset.sum_neg_distrib]
    have H := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ (h i).2.1)
    simp only [log_mul ha.ne' (hy _).ne', neg_add, Finset.sum_add_distrib, Finset.sum_neg_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at H
    convert H using 1
    · field_simp
      ring
    · rw [Finset.sum_neg_distrib]
  · unfold penalty avg
    apply (div_le_iff₀ hN).mpr
    rw [← Finset.sum_neg_distrib]
    have H := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ (h i).2.2)
    simp only [log_mul ha.ne' (hy _).ne', sub_add_eq_sub_sub, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum] at H
    field_simp
    linarith

theorem penalty_antitone {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) : penalty y b ≤ penalty y a := by
  unfold penalty
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
  apply neg_le_neg
  apply Finset.sum_le_sum
  intro i _
  apply log_le_log (gap_pos (mul_pos ha (hy i)))
  exact sub_le_sub_left (exp_le_exp.mpr (neg_le_neg
    (mul_le_mul_of_nonneg_right hab (hy i).le))) _

theorem avg_pos (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) : 0 < avg y := by
  exact div_pos (Finset.sum_pos (fun i _ ↦ hy i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩)
    (Nat.cast_pos.mpr hn)

theorem log_minus_linear {d : ℝ} (hd : 0 < d) (C : ℝ) :
    Tendsto (fun a : ℝ ↦ log a - d * a + C) atTop atBot := by
  have hlog : Tendsto (fun a : ℝ ↦ log a / a) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have h := (hlog.eventually (gt_mem_nhds (half_pos hd))).and
    (eventually_gt_atTop (0 : ℝ))
  have hlin : Tendsto (fun a : ℝ ↦ -(d / 2) * a + C) atTop atBot :=
    tendsto_atBot_add_const_right _ C
      (tendsto_id.const_mul_atTop_of_neg (show -(d / 2) < 0 by linarith))
  apply tendsto_atBot_mono' atTop _ hlin
  filter_upwards [h] with a ha
  have := (div_lt_iff₀ ha.2).mp ha.1
  linarith



/-- A uniform, deterministic refinement of the held-first-shape
finite-sample compactification. The low-window mass replaces the
weight of a single observation, which would vanish asymptotically. -/
theorem uniform_box {p : ℝ} (hp : 0<p) {m₀ m₁ G b η : ℝ}
    (hm₀ : 0<m₀) (hm₁ : m₀≤m₁) (hG : 0≤G) (hb : 0<b) (hb₀ : b<m₀) (hη : 0<η)
    (L : ℝ) :
    ∃ A B U V : ℝ, 0<A ∧ 0<U ∧ ∀ (n : ℕ) (_ : 0<n) (y : Fin n→ℝ),
      (∀ i,0<y i) → m₀≤avg y → avg y≤m₁ → |avg (fun i ↦ log (y i))|≤G →
      (∀ a>0,η*exp (-a*b)≤penalty y a) →
      ∀ q a : ℝ, 0<q → 0<a → L≤objective y p (q,a) →
        a∈Icc A B ∧ q∈Icc U V := by
  obtain ⟨C,hsmall,hlarge⟩ := logBeta_bounds hp
  let T (a : ℝ) := -log a-G
  have hT : Tendsto T (𝓝[>] 0) atTop :=
    tendsto_atTop_add_const_right _ (-G) (tendsto_neg_atBot_atTop.comp tendsto_log_nhdsGT_zero)
  have hfirst : Tendsto (fun a : ℝ ↦ m₁+G+C-1-log (T a)) (𝓝[>] 0) atBot :=
    tendsto_atBot_add_const_left _ _ (tendsto_neg_atTop_atBot.comp (tendsto_log_atTop.comp hT))
  have hsecond : Tendsto (fun a : ℝ ↦ log a+C) (𝓝[>] 0) atBot :=
    tendsto_atBot_add_const_right _ C tendsto_log_nhdsGT_zero
  obtain ⟨A,hA,hAt⟩ := (nhdsGT_basis (0:ℝ)).eventually_iff.mp
    (show ∀ᶠ a : ℝ in 𝓝[>] 0,a≤1 ∧ p<T a ∧ m₁+G+C-1-log (T a)<L ∧ log a+C<L from by
      filter_upwards [(nhdsGT_basis (0:ℝ)).mem_of_mem zero_lt_one,
        hT.eventually_gt_atTop p,hfirst.eventually_lt_atBot L,hsecond.eventually_lt_atBot L] with a ha ht hf hs
      exact ⟨ha.2.le,ht,hf,hs⟩)
  obtain ⟨B,hBt⟩ := eventually_atTop.mp
    (show ∀ᶠ a : ℝ in atTop, 1≤a ∧ log a-p*(m₀-b)*a+(C+m₁+G+p*(log p-log η-1))<L ∧
      log a-p*m₀*a+(C+m₁+G)<L from by
      filter_upwards [eventually_ge_atTop (1:ℝ),
        (log_minus_linear (mul_pos hp (sub_pos.mpr hb₀)) (C+m₁+G+p*(log p-log η-1))).eventually_lt_atBot L,
        (log_minus_linear (mul_pos hp hm₀) (C+m₁+G)).eventually_lt_atBot L] with a ha h1 h2
      exact ⟨ha,h1,h2⟩)
  let B' := max B A
  let K := log B'+A*m₁-log A+G+C
  let D := η*exp (-B'*b)
  have hB' : 0<B' := hA.trans_le (le_max_right _ _)
  have hD : 0<D := mul_pos hη (exp_pos _)
  obtain ⟨U,hU,hUt⟩ := (nhdsGT_basis (0:ℝ)).eventually_iff.mp
    (show ∀ᶠ q : ℝ in 𝓝[>] 0,q≤1 ∧ log q+K<L from by
      filter_upwards [(nhdsGT_basis (0:ℝ)).mem_of_mem zero_lt_one,
        (tendsto_atBot_add_const_right _ K tendsto_log_nhdsGT_zero).eventually_lt_atBot L] with q hq hlt
      exact ⟨hq.2.le,hlt⟩)
  obtain ⟨V,hVt⟩ := eventually_atTop.mp
    (show ∀ᶠ q : ℝ in atTop,1≤q ∧ p*(log q-(D/p)*q)+K<L from by
      have ht := ((log_minus_linear (div_pos hD hp) 0).congr (fun q ↦ add_zero _)).const_mul_atBot hp
      filter_upwards [eventually_ge_atTop (1:ℝ),
        (tendsto_atBot_add_const_right _ K ht).eventually_lt_atBot L] with q hq hlt
      exact ⟨hq,hlt⟩)
  refine ⟨A,B',U,V,hA,hU,?_⟩
  intro n hn y hy hmean₀ hmean₁ hlogmean hwindow q a hq ha hlevel
  let m := avg y
  let g := avg (fun i ↦ log (y i))
  have hm : 0<m := hm₀.trans_le hmean₀
  have hg₀ : -G≤g := (abs_le.mp hlogmean).1
  have hg₁ : g≤G := (abs_le.mp hlogmean).2
  have hR := penalty_bounds hn hy ha
  have hpos : 0<penalty y a := (mul_pos hη (exp_pos _)).trans_le (hwindow a ha)
  have hA' : A≤a := by
    by_contra! haa
    obtain ⟨ha₁,hT₀,hF,hS⟩ := hAt ⟨ha,haa⟩
    have hTle : T a≤penalty y a := by dsimp [T]; linarith [hR.2.1]
    have hlog := log_le_log (hp.trans hT₀) hTle
    have hneg := mul_nonneg (mul_nonneg hp.le ha.le) hm.le
    by_cases hq₁ : q≤1
    · have hopt := log_le_sub_one_of_pos (mul_pos hq hpos)
      rw [log_mul hq.ne' hpos.ne'] at hopt
      have ham : a*m≤m₁ := (mul_le_of_le_one_left hm.le ha₁).trans hmean₁
      have hB := hsmall q ⟨hq,hq₁⟩
      unfold objective at hlevel
      dsimp only at hlevel
      change m₁+G+C-1-log (T a)<L at hF
      nlinarith [hR.2.2]
    · have hql : 1≤q := le_of_not_ge hq₁
      have hlog := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hq) hp.le
      have hmul := mul_le_mul_of_nonneg_left (le_of_lt (hT₀.trans_le hTle)) (sub_nonneg.mpr hql)
      have hB := hlarge q hql
      unfold objective at hlevel
      dsimp only at hlevel
      nlinarith
  have hB'' : a≤B' := by
    by_contra! hab
    obtain ⟨ha₁,hF,hF'⟩ := hBt a ((le_max_left _ _).trans hab.le)
    have hupper : penalty y a≤m₁+G := by
      have H := penalty_antitone hy one_pos ha₁
      have H' := (penalty_bounds hn hy one_pos).2.2
      rw [one_mul,log_one,sub_zero] at H'
      linarith
    have hbase := mul_le_mul_of_nonneg_left hmean₀ (mul_nonneg hp.le ha.le)
    by_cases hq₁ : q≤1
    · have hlog := log_nonpos hq.le hq₁
      have hB := hsmall q ⟨hq,hq₁⟩
      unfold objective at hlevel
      dsimp only at hlevel
      nlinarith [mul_nonneg hq.le hpos.le]
    · have hql : 1≤q := le_of_not_ge hq₁
      have hu := log_le_sub_one_of_pos (div_pos (mul_pos hq hpos) hp)
      rw [log_div (mul_pos hq hpos).ne' hp.ne',log_mul hq.ne' hpos.ne'] at hu
      have hu' := mul_le_mul_of_nonneg_left hu hp.le
      rw [mul_sub p (q * penalty y a / p) 1,mul_div_cancel₀ _ hp.ne',mul_one] at hu'
      have hl := log_le_log (mul_pos hη (exp_pos _)) (hwindow a ha)
      rw [log_mul hη.ne' (exp_pos _).ne',log_exp] at hl
      have hpl := mul_le_mul_of_nonneg_left hl hp.le
      have hB := hlarge q hql
      unfold objective at hlevel
      dsimp only at hlevel
      nlinarith
  have hlo : D≤penalty y a := by
    apply le_trans _ (hwindow a ha)
    unfold D
    gcongr
  have hhi : penalty y a≤A*m₁-log A+G := by
    have H := penalty_antitone hy hA hA'
    have H' := (penalty_bounds hn hy hA).2.2
    exact H.trans (H'.trans (by linarith [mul_le_mul_of_nonneg_left hmean₁ hA.le]))
  have hloga := log_le_log ha hB''
  have hneg := mul_nonneg (mul_nonneg hp.le ha.le) hm.le
  have hqlo : U≤q := by
    by_contra! hh
    obtain ⟨hq₁,hlt⟩ := hUt ⟨hq,hh⟩
    have hB := hsmall q ⟨hq,hq₁⟩
    unfold objective at hlevel
    dsimp [K] at hlt
    dsimp only at hlevel
    nlinarith [mul_nonneg hq.le hpos.le]
  have hqhi : q≤V := by
    by_contra! hh
    obtain ⟨hq₁,hlt⟩ := hVt q hh.le
    have hB := hlarge q hq₁
    have hmul := mul_le_mul_of_nonneg_left hlo hq.le
    unfold objective at hlevel
    dsimp [K] at hlt
    rw [mul_sub,← mul_assoc,mul_div_cancel₀ _ hp.ne'] at hlt
    dsimp only at hlevel
    nlinarith
  exact ⟨⟨hA',hB''⟩,⟨hqlo,hqhi⟩⟩

end
end Asymptotics.GenBetaConditionalHeldLowerBounds
