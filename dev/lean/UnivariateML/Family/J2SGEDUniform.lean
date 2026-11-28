module

public import UnivariateML.Family.SG3Uniform

-- Open the body of the public height definition for the local definitional equality.
import all UnivariateML.Family.SG3Uniform
import Mathlib.Tactic

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.J2SGEDUniform

open SG3Uniform

private noncomputable def a (t : ℝ) := Gamma (1+t)
private noncomputable def k (t : ℝ) := Gamma (1+2*t) / (2*a t)

private theorem gamma_cont {s : ℝ} (hs : 0 < s) : ContinuousAt Gamma s :=
  (differentiableAt_Gamma fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m]).continuousAt

private theorem gamma_pos_arg {t : ℝ} (ht : 0 ≤ t) (j : ℝ) (hj : 0 ≤ j) :
    0 < Gamma (1+j*t) := Gamma_pos_of_pos (by positivity)

private theorem moment_cont {t : ℝ} (ht : 0 ≤ t) :
    ContinuousAt a t ∧ ContinuousAt k t := by
  have ha : ContinuousAt a t := by
    unfold a
    exact (gamma_cont (show 0 < 1+t by positivity)).comp
      (show ContinuousAt (fun y : ℝ ↦ 1+y) t by fun_prop)
  have hk : ContinuousAt k t := by
    unfold k
    have harg : ContinuousAt (fun y : ℝ ↦ 1+2*y) t := by fun_prop
    have hg : ContinuousAt Gamma ((fun y : ℝ ↦ 1+2*y) t) :=
      gamma_cont (show 0 < 1+2*t by positivity)
    have hΓ : ContinuousAt (fun y : ℝ ↦ Gamma (1+2*y)) t := hg.comp (f := fun y : ℝ ↦ 1+2*y) harg
    exact hΓ.div (by fun_prop) (mul_pos (by norm_num)
      (Gamma_pos_of_pos (show 0 < 1+t by positivity))).ne'
  exact ⟨ha,hk⟩

private noncomputable def meanRatio (z r : ℝ) (y : ℝ × ℝ) :=
  max 0 (2*r*y.1 + 2*k y.2*z) / (1+z)

private noncomputable def meanFactor (z r : ℝ) (y : ℝ × ℝ) :=
  exp (-((meanRatio z r y) ^ (1/y.2)))

private theorem height_eq {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) (y : ℝ × ℝ) :
    heldMeanHeight x μ z y =
      (y.1 / a y.2)^n * ∏ i, meanFactor z (x i-μ) y * meanFactor (-z) (μ-x i) y := rfl

private theorem meanRatio_cont {y : ℝ × ℝ} (ht : 0 ≤ y.2) (z r : ℝ) :
    ContinuousAt (meanRatio z r) y := by
  unfold meanRatio
  have hk : ContinuousAt (fun q : ℝ × ℝ ↦ k q.2) y :=
    ((moment_cont ht).2).comp continuousAt_snd
  fun_prop

private theorem heldMean_cont {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) {y : ℝ × ℝ} (ht : 0 < y.2) :
    ContinuousAt (heldMeanHeight x μ z) y := by
  simp only [show heldMeanHeight x μ z = _ from funext (height_eq x μ z)]
  apply ContinuousAt.mul
  · have ha := ((moment_cont ht.le).1).comp continuousAt_snd (x := y)
    apply ContinuousAt.pow
    exact continuousAt_fst.div ha (Gamma_pos_of_pos (by positivity)).ne'
  apply tendsto_finsetProd Finset.univ
  intro i _
  have h (e r : ℝ) : ContinuousAt (meanFactor e r) y := by
    unfold meanFactor
    apply continuous_exp.continuousAt.comp
    apply ContinuousAt.neg
    exact (continuousAt_rpow _ (Or.inr (one_div_pos.mpr ht))).comp₂
      (meanRatio_cont ht.le e r) (by fun_prop (disch := exact ht.ne'))
  exact ((h z _).mul (h (-z) _)).tendsto

private theorem meanRatio_face {z r u : ℝ} (_hz : -1 < z) :
    meanRatio z r (u,0) = max 0 (2*r*u+z) / (1+z) := by
  unfold meanRatio
  have hk : k 0 = 1/2 := by norm_num [k,a]
  simp [hk]

private theorem meanRatio_strict {z r u : ℝ} (hz : -1 < z) (hs : r*u < 1/2) :
    meanRatio z r (u,0) < 1 := by
  rw [meanRatio_face hz]
  have hz' : 0 < 1+z := by linarith
  exact (div_lt_iff₀ hz').mpr (by simpa only [one_mul] using max_lt hz' (by linarith))

private theorem meanRatio_outside {z r u : ℝ} (hz : -1 < z) (hs : 1/2 < r*u) :
    1 < meanRatio z r (u,0) := by
  rw [meanRatio_face hz]
  have hz' : 0 < 1+z := by linarith
  exact (lt_div_iff₀ hz').mpr (by simpa only [one_mul] using
    (show 1+z < 2*r*u+z by linarith).trans_le (le_max_right _ _))

private theorem mean_support_path {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z u : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hs : ∀ i, |x i-μ| * u < 1/2) (hu : 0 ≤ u) :
    Tendsto (fun t ↦ heldMeanHeight x μ z (u,t)) (𝓝[>] 0) (𝓝 (u^n)) := by
  have hpe : ContinuousAt (fun t : ℝ ↦ u / a t) 0 :=
    continuousAt_const.div (moment_cont (le_rfl : (0:ℝ) ≤ 0)).1 (by simp [a])
  have hpeak := hpe.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  rw [show a 0 = 1 by simp [a], div_one] at hpeak
  have ht : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  have hfac {e r : ℝ} (he : -1 < e) (hr : r*u < 1/2) :
      Tendsto (fun t ↦ meanFactor e r (u,t)) (𝓝[>] 0) (𝓝 1) := by
    have hc : ContinuousAt (fun t : ℝ ↦ meanRatio e r (u,t)) 0 :=
      (meanRatio_cont (y := (u,0)) (le_rfl : (0:ℝ) ≤ 0) e r).comp
        (show ContinuousAt (fun t : ℝ ↦ (u,t)) 0 by fun_prop)
    have hl := SG3Localization.uniform_loss_inside (meanRatio_strict he hr)
      (hc.tendsto.mono_left nhdsWithin_le_nhds) ht
      (Eventually.of_forall (fun _ ↦ div_nonneg (le_max_left _ _) (by linarith)))
    unfold meanFactor
    simpa only [Function.comp_def, neg_zero, exp_zero] using
      continuous_exp.continuousAt.tendsto.comp hl.neg
  have hprod : Tendsto (fun t ↦ ∏ i, meanFactor z (x i-μ) (u,t) *
      meanFactor (-z) (μ-x i) (u,t)) (𝓝[>] 0) (𝓝 1) := by
    have h := tendsto_finsetProd (Finset.univ : Finset (Fin n)) (a := fun _ ↦ 1*1) (fun i _ ↦
      (hfac hz.1 ((mul_le_mul_of_nonneg_right (le_abs_self (x i-μ)) hu).trans_lt (hs i))).mul
      (hfac (e := -z) (by linarith [hz.2]) ((mul_le_mul_of_nonneg_right
        (show μ-x i ≤ |x i-μ| by simpa only [neg_sub] using neg_le_abs (x i-μ)) hu).trans_lt (hs i))))
    simpa using h
  simpa only [height_eq, mul_one] using (hpeak.pow n).mul hprod

private theorem meanFactor_le_one {e r : ℝ} (he : -1 < e) (y : ℝ × ℝ) :
    meanFactor e r y ≤ 1 := by
  unfold meanFactor meanRatio
  exact exp_le_one_iff.mpr (neg_nonpos.mpr
    (rpow_nonneg (div_nonneg (le_max_left _ _) (by linarith)) _))

private theorem meanFactor_pos (e r : ℝ) (y : ℝ × ℝ) : 0 < meanFactor e r y := exp_pos _

private theorem mean_peak_band {n : ℕ} (x : Fin n → ℝ) (μ z : ℝ) {y : ℝ × ℝ}
    (hu : 0 < y.1) (ht : 0 ≤ y.2) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    0 < heldMeanHeight x μ z y ∧ heldMeanHeight x μ z y ≤ (y.1 / a y.2)^n := by
  have hpeak : 0 < y.1 / a y.2 := div_pos hu (Gamma_pos_of_pos (by positivity))
  rw [height_eq]
  unfold meanFactor
  refine ⟨mul_pos (pow_pos hpeak _) (Finset.prod_pos fun _ _ ↦ mul_pos (exp_pos _) (exp_pos _)),?_⟩
  conv_rhs => rw [← mul_one ((y.1 / a y.2)^n)]
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg hpeak.le _)
  apply Finset.prod_le_one₀
  · intro i _
    positivity
  · intro i _
    exact (mul_le_of_le_one_right (exp_pos _).le
      (meanFactor_le_one (by linarith [hz.2]) y)).trans (meanFactor_le_one hz.1 y)

private theorem a_lower_bound :
    ∃ c > 0, ∀ t ∈ Icc (0 : ℝ) 1, c ≤ a t := by
  have hc : ContinuousOn a (Icc (0 : ℝ) 1) := fun t ht ↦
    (moment_cont ht.1).1.continuousWithinAt
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMinOn ⟨0,by norm_num⟩ hc
  exact ⟨a t,Gamma_pos_of_pos (by positivity [ht.1]),fun r hr ↦ hm hr⟩

private theorem heldMean_le_factor {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z : ℝ}
    (i : Fin n) (hz : z ∈ Ioo (-1 : ℝ) 1) {y : ℝ × ℝ} (hu : 0 < y.1) (ht : 0 ≤ y.2) :
    heldMeanHeight x μ z y ≤ (y.1/a y.2)^n * meanFactor z (x i-μ) y ∧
    heldMeanHeight x μ z y ≤ (y.1/a y.2)^n * meanFactor (-z) (μ-x i) y := by
  have h₁ : -1 < -z := by linarith [hz.2]
  have hpeak : 0 ≤ (y.1/a y.2)^n := pow_nonneg
    (div_pos hu (Gamma_pos_of_pos (by positivity))).le _
  let f := fun j ↦ meanFactor z (x j-μ) y * meanFactor (-z) (μ-x j) y
  have hpos (j : Fin n) : 0 ≤ f j := (mul_pos (meanFactor_pos _ _ _) (meanFactor_pos _ _ _)).le
  have hone (j : Fin n) : f j ≤ 1 :=
    (mul_le_of_le_one_right (meanFactor_pos _ _ _).le (meanFactor_le_one h₁ y)).trans
      (meanFactor_le_one hz.1 y)
  have hprod : (∏ j, f j) ≤ f i := by
    rw [← Finset.mul_prod_erase Finset.univ f (Finset.mem_univ i)]
    exact mul_le_of_le_one_right (hpos i) (Finset.prod_le_one₀ (fun j _ ↦ hpos j)
      (fun j _ ↦ hone j))
  rw [height_eq]
  exact ⟨mul_le_mul_of_nonneg_left (hprod.trans (mul_le_of_le_one_right
    (meanFactor_pos _ _ _).le (meanFactor_le_one h₁ y))) hpeak,
    mul_le_mul_of_nonneg_left (hprod.trans (mul_le_of_le_one_left
      (meanFactor_pos _ _ _).le (meanFactor_le_one hz.1 y))) hpeak⟩

private theorem heldMean_limit_classification {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z M ρ : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hM : 0 < M) (hρ : 0 < ρ)
    (hi : ∃ i, |x i-μ| = ρ)
    {y : ℕ → ℝ × ℝ} {b : ℝ × ℝ}
    (hy : ∀ᶠ j in atTop, y j ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1)
    (hb : Tendsto y atTop (𝓝 b)) (hf : Tendsto (heldMeanHeight x μ z ∘ y) atTop (𝓝 M)) :
    (b ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1 ∧ heldMeanHeight x μ z b = M) ∨
      (b.2 = 0 ∧ b.1 ≤ 1/(2*ρ) ∧ M ≤ b.1^n) := by
  let K := Ici (0 : ℝ) ×ˢ Icc (0 : ℝ) 1
  have hbK : b ∈ K := (isClosed_Ici.prod isClosed_Icc : IsClosed K).mem_of_tendsto hb
    (hy.mono fun _ h ↦ ⟨h.1.le,h.2.1.le,h.2.2⟩)
  have hB : 0 < a b.2 := Gamma_pos_of_pos (by positivity [hbK.2.1])
  have hsnd : Tendsto (fun j ↦ (y j).2) atTop (𝓝 b.2) :=
    continuous_snd.continuousAt.tendsto.comp hb
  have hfst : Tendsto (fun j ↦ (y j).1) atTop (𝓝 b.1) :=
    continuous_fst.continuousAt.tendsto.comp hb
  have hca := (moment_cont hbK.2.1).1.tendsto.comp hsnd
  have hpk := (hfst.div hca hB.ne').pow n
  have hlim : M ≤ (b.1/a b.2)^n := le_of_tendsto_of_tendsto hf hpk
    (hy.mono fun j hj ↦ (mean_peak_band x μ z hj.1 hj.2.1.le hz).2)
  have hbu : 0 < b.1 := by
    by_contra! h
    have h0 : b.1 = 0 := le_antisymm h hbK.1
    by_cases hn : n = 0
    · obtain ⟨i,_⟩ := hi
      exact (Fin.elim0 (hn ▸ i) : False)
    · rw [h0,zero_div,zero_pow hn] at hlim
      exact hM.not_ge hlim
  rcases hbK.2.1.eq_or_lt with h0 | ht
  · right
    have h0' : b.2 = 0 := h0.symm
    have hup : b.1 ≤ 1/(2*ρ) := by
      by_contra! h
      obtain ⟨i,hi⟩ := hi
      have hp : 1/2 < ρ*b.1 := by
        have hh := (div_lt_iff₀ (show 0 < 2*ρ by positivity)).mp h
        nlinarith
      let r := x i-μ
      have ht₀ : Tendsto (fun j ↦ (y j).2) atTop (𝓝[>] 0) :=
        tendsto_inf.mpr ⟨h0' ▸ hsnd,tendsto_principal.mpr (hy.mono fun _ h ↦ h.2.1)⟩
      have hsh : Tendsto (fun j ↦ 1/(y j).2) atTop atTop := by
        simpa only [one_div, Function.comp_def] using tendsto_inv_nhdsGT_zero.comp ht₀
      have hcontr {e v : ℝ} (he : -1 < e) (hv : 1/2 < v*b.1)
          (hc : ∀ᶠ j in atTop, heldMeanHeight x μ z (y j) ≤
            ((y j).1/a (y j).2)^n * meanFactor e v (y j)) : False := by
        have hR := (meanRatio_cont hbK.2.1 e v).tendsto.comp hb
        have hR' : 1 < meanRatio e v b := by
          rw [show b = (b.1,0) from Prod.ext rfl h0']
          exact meanRatio_outside he hv
        have hl := SG3Localization.uniform_loss_outside hR' hR hsh
        have hzlim : Tendsto (fun j ↦ meanFactor e v (y j)) atTop (𝓝 0) :=
          tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hl)
        have hh := hpk.mul hzlim
        rw [mul_zero] at hh
        exact hM.not_ge (le_of_tendsto_of_tendsto hf hh hc)
      rcases le_or_gt 0 r with hr | hr
      · have he : r = ρ := (abs_of_nonneg hr) ▸ hi
        exact hcontr (e := z) (v := r) hz.1 (by rwa [he])
          (hy.mono fun j hj ↦ (heldMean_le_factor x μ i hz hj.1 hj.2.1.le).1)
      · have he : -r = ρ := (abs_of_neg hr) ▸ hi
        have he' : μ-x i = ρ := by dsimp [r] at he; linarith
        exact hcontr (e := -z) (v := μ-x i) (by linarith [hz.2]) (by rwa [he'])
          (hy.mono fun j hj ↦ (heldMean_le_factor x μ i hz hj.1 hj.2.1.le).2)
    rw [h0',show a 0=1 by simp [a],div_one] at hlim
    exact ⟨h0', hup, hlim⟩
  · exact Or.inl ⟨⟨hbu,ht,hbK.2.2⟩,
      tendsto_nhds_unique ((heldMean_cont x μ z ht).tendsto.comp hb) hf⟩

private theorem uniform_recovery {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {z ρ : ℝ}
    (hz : z ∈ Ioo (-1 : ℝ) 1) (hρ : 0 < ρ) (hx : ∀ i, |x i - μ| ≤ ρ) :
    let U := 1 / (2 * ρ)
    ∃ y : ℕ → ℝ × ℝ, (∀ j, y j ∈ Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1) ∧
      Tendsto y atTop (𝓝 (U, 0)) ∧
      Tendsto (heldMeanHeight x μ z ∘ y) atTop (𝓝 (U ^ n)) := by
  intro U
  let E := Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1
  let F := heldMeanHeight x μ z
  let G := (fun y ↦ (y, F y)) '' E
  have hU : 0 < U := by dsimp [U]; positivity
  have hu (u : ℝ) (hu : u ∈ Ioo 0 U) : ((u, 0), u ^ n) ∈ closure G := by
    have hr : ρ * u < 1 / 2 := by
      have h := (lt_div_iff₀ (show 0 < 2 * ρ by positivity)).mp hu.2
      nlinarith
    have hsupport (i : Fin n) : |x i - μ| * u < 1 / 2 :=
      (mul_le_mul_of_nonneg_right (hx i) hu.1.le).trans_lt hr
    have ht : Tendsto (fun t : ℝ ↦ (u, t)) (𝓝[>] 0) (𝓝 (u, 0)) :=
      tendsto_const_nhds.prodMk_nhds nhdsWithin_le_nhds
    apply mem_closure_of_tendsto (ht.prodMk_nhds (mean_support_path x μ hz hsupport hu.1.le))
    filter_upwards [Ioo_mem_nhdsGT (show (0 : ℝ) < 1 by norm_num)] with t ht
    exact mem_image_of_mem _ (show (u,t) ∈ E from ⟨hu.1, Ioo_subset_Ioc_self ht⟩)
  have hlim : Tendsto (fun u : ℝ ↦ ((u, (0 : ℝ)), u ^ n)) (𝓝[<] U) (𝓝 ((U, 0), U ^ n)) :=
    ((show Continuous (fun u : ℝ ↦ ((u, (0 : ℝ)), u ^ n)) by fun_prop).continuousAt
      (x := U)).tendsto.mono_left nhdsWithin_le_nhds
  have htarget : ((U, 0), U ^ n) ∈ closure G :=
    isClosed_closure.mem_of_tendsto hlim ((show ∀ᶠ u in 𝓝[<] U, u ∈ Ioo 0 U from Ioo_mem_nhdsLT hU).mono
      fun u h ↦ hu u h)
  obtain ⟨g, hg, hseq⟩ := mem_closure_iff_seq_limit.mp htarget
  choose y hy he using hg
  have hf : Tendsto (fun j ↦ (y j, F (y j))) atTop (𝓝 ((U, 0), U ^ n)) :=
    hseq.congr (fun j ↦ (he j).symm)
  exact ⟨y, hy, continuous_fst.continuousAt.tendsto.comp hf,
    continuous_snd.continuousAt.tendsto.comp hf⟩

/-- Atlas: sged, mean+xi held, failure. Zero residuals permit scale
collapse. Otherwise the tight centered uniform has inverse width
(1/(2ρ)) and is reached jointly with its unpenalized sample height.
On nonattainment every maximizing sequence converges to this chart point. -/
theorem heldMean_failure_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMeanHeight x μ z
    let E := Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1
    ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u, 1)) atTop atTop ∧
      (∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ E) →
        Tendsto (F ∘ y) atTop atTop → Tendsto (fun j ↦ (y j).1) atTop atTop) ∧
      ¬ ∃ y ∈ E, IsMaxOn F E y) ∨
    (∃ i : Fin n, 0 < |x i - μ| ∧ (∀ j, |x j - μ| ≤ |x i - μ|) ∧
      let U := 1 / (2 * |x i - μ|)
      let H := U ^ n
      ((∃ y ∈ E, IsMaxOn F E y) ↔ ∃ y ∈ E, H ≤ F y) ∧
      (∃ y : ℕ → ℝ × ℝ, (∀ j, y j ∈ E) ∧
        Tendsto y atTop (𝓝 (U, 0)) ∧
        Tendsto (fun j ↦ (y j).2⁻¹) atTop atTop ∧ Tendsto (F ∘ y) atTop (𝓝 H)) ∧
      ((¬ ∃ y ∈ E, IsMaxOn F E y) →
        sSup (F '' E) = H ∧ ∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ E) →
          Tendsto (F ∘ y) atTop (𝓝 H) → Tendsto y atTop (𝓝 (U, 0)))) := by
  intro F E
  obtain ⟨hzero, hcollapse, hno⟩ | ⟨i, hi, hx, hc, hf⟩ := heldMean_criterion_failure hn x μ hz
  · left
    refine ⟨hzero, hcollapse, ?_, hno⟩
    intro y hy hv
    obtain ⟨g,hg,hG⟩ := a_lower_bound
    apply tendsto_atTop.mpr
    intro b
    filter_upwards [hy, hv.eventually (eventually_gt_atTop ((max b 0 / g) ^ n))] with j hj hval
    by_contra! hb
    have ha := hG (y j).2 ⟨hj.2.1.le, hj.2.2⟩
    have hbound := (mean_peak_band x μ z hj.1 hj.2.1.le hz).2
    exact hval.not_ge (hbound.trans (pow_le_pow_left₀
      (div_nonneg hj.1.le (hg.trans_le ha).le)
      ((div_le_div_of_nonneg_left hj.1.le hg ha).trans
        (div_le_div_of_nonneg_right (hb.le.trans (le_max_left _ _)) hg.le)) _))
  · right
    obtain ⟨u, hu, ht, hh⟩ := uniform_recovery x μ hz hi hx
    have ht₀ : Tendsto (fun j ↦ (u j).2) atTop (𝓝[>] (0 : ℝ)) :=
      tendsto_inf.mpr ⟨continuous_snd.continuousAt.tendsto.comp ht,
        tendsto_principal.mpr (Eventually.of_forall fun j ↦ (hu j).2.1)⟩
    refine ⟨i, hi, hx, hc, ⟨u, hu, ht, tendsto_inv_nhdsGT_zero.comp ht₀, hh⟩, ?_⟩
    intro hno
    let U := 1 / (2 * |x i - μ|)
    let H := U ^ n
    have hU : 0 < U := by dsimp [U]; positivity
    have hH : 0 < H := pow_pos hU _
    refine ⟨(hf hno).1, ?_⟩
    intro y hy hv
    obtain ⟨B,hB,hbound⟩ := heldMean_scale_localization hz
      (show ∃ j, x j ≠ μ from ⟨i, fun h ↦ by simp [h] at hi⟩) (half_pos hH)
    let K := Icc (0 : ℝ) B ×ˢ Icc (0 : ℝ) 1
    have hK : ∀ᶠ j in atTop, y j ∈ K := by
      filter_upwards [hy, hv.eventually (lt_mem_nhds (half_lt_self hH))] with j hj hvj
      refine ⟨⟨hj.1.le, ?_⟩, ⟨hj.2.1.le, hj.2.2⟩⟩
      by_contra! h
      exact hvj.not_gt (hbound _ h.le _ hj.2)
    by_contra h
    rw [tendsto_def] at h
    push Not at h
    obtain ⟨s, hs, hs'⟩ := h
    obtain ⟨v, hvs, hvopen, hUv⟩ := mem_nhds_iff.mp hs
    have hfreq : ∃ᶠ j in atTop, y j ∈ K \ v := by
      have hnot : ∃ᶠ j in atTop, y j ∉ s := not_eventually.mp hs'
      exact (hnot.and_eventually hK).mono (fun _ h ↦ ⟨h.2, fun hv ↦ h.1 (hvs hv)⟩)
    obtain ⟨b, hb, φ, hφ, hseq⟩ :=
      ((isCompact_Icc.prod isCompact_Icc).diff hvopen).tendsto_subseq' hfreq
    have hsub := heldMean_limit_classification x μ hz hH hi ⟨i,rfl⟩
      (hφ.tendsto_atTop.eventually hy) hseq (hv.comp hφ.tendsto_atTop)
    have hb' : b = (U, 0) := by
      rcases hsub with ⟨he, hbval⟩ | ⟨ht0, hu, hval⟩
      · exact (hno (hc.mpr ⟨b, he, hbval.ge⟩)).elim
      · refine Prod.ext (le_antisymm hu ?_) ht0
        by_contra! hlt
        exact hval.not_gt (pow_lt_pow_left₀ hlt hb.1.1.1 hn.ne')
    exact hb.2 (hb' ▸ hUv)

end UnivariateML.J2SGEDUniform

end
