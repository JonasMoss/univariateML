module

public import UnivariateML.Family.Gamma
public import UnivariateML.Family.SG4FreeWidth
public import UnivariateML.Family.SG4HeldMoments
public import UnivariateML.Family.SG4HeldSd
public import UnivariateML.Family.SG4TwoLevel

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML

open SG4Chart

private theorem j6_sged_height_pos {n : ℕ} {x : Fin n → ℝ} {D : Set Chart}
    {F : ℝ} {p : Chart} (hp : p ∈ D) (hf : p ∈ finite)
    (hF : IsLUB (value x '' D) F) : 0 < F := by
  have hΓ : 0 < normalizer p.2.2.1 :=
    Gamma_pos_of_pos (add_pos one_pos hf.2.2.1.1)
  have hval : 0 < value x p :=
    mul_pos (pow_pos (inv_pos.mpr (mul_pos hf.2.1 hΓ)) _) (exp_pos _)
  exact hval.trans_le (hF.1 (mem_image_of_mem _ hp))

end UnivariateML

namespace UnivariateML.SG4FreeWidth

open SG4Chart

/-- Atlas sged / mean / failure. The boundary comparison and cluster
classification include a single sequence realizing two tied winning faces. -/
theorem j6_heldMean_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let D := domain (some μ)
    let C := limitDomain (some μ)
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    (((∀ i, x i = μ) ∧ Tendsto (fun u : ℝ ↦ f (μ,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i, x i ≠ μ) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F))) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        face x a = F → face x b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b)) := by
  intro D C f F
  refine ⟨heldMean_criterion_failure hn x μ, ?_⟩
  intro a b ha hb hA hB hF
  let p : Chart := (μ, 1, 1, 0)
  have hf : p ∈ finite := by norm_num [p, finite]
  have hpD : p ∈ D := by
    refine ⟨hf, ?_⟩
    intro m hm
    change μ + moment 2 1 * 0 * 1 = m
    simpa using Option.some.inj hm
  have hp := j6_sged_height_pos hpD hf hF
  simpa only [hA] using tied_face_sequences x (μ := some μ) ha hb
    (hA.trans hB.symm) (hp.trans_eq hA.symm)

end UnivariateML.SG4FreeWidth

namespace UnivariateML.SG4HeldMoments

open SG4Chart

/-- Atlas sged / mean+sd / failure. The boundary comparison and cluster
classification include a single sequence realizing two tied winning faces. -/
theorem j6_heldMoments_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) :
    let D := domain μ σ
    let C := limitDomain μ σ
    let f := value x
    let E := face x μ σ
    let F := sSup (SG4Envelope.faceHeights D C E)
    (IsLUB (SG4Envelope.faceHeights D C E) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F)) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        E a = F → E b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b)) := by
  intro D C f E F
  refine ⟨criterion_failure hn x hσ, ?_⟩
  intro a b ha hb hA hB hF
  let p : Chart := (μ, sdWidth σ 1 0, 1, 0)
  have hf : p ∈ finite :=
    ⟨mem_univ _, sdWidth_pos hσ zero_le_one _, by norm_num, by norm_num⟩
  have hpD : p ∈ D := by
    refine ⟨⟨hf, ?_⟩, (heldSd_width (p := p) zero_le_one).mpr rfl⟩
    change μ + moment 2 1 * 0 * sdWidth σ 1 0 = μ
    simp
  have hp := j6_sged_height_pos hpD hf hF
  have hA' : face x μ σ a = F := hA
  simpa only [hA'] using tied_face_sequences x hσ ha hb
    (hA.trans hB.symm) (hp.trans_eq hA.symm)

end UnivariateML.SG4HeldMoments

namespace UnivariateML.SG4HeldSd

open SG4Chart
open SG4HeldSdSkew (count)

private theorem j6_log_gamma_deriv {u : ℝ} (hu : 0 < u) :
    HasDerivAt (fun u ↦ log (Real.Gamma u)) (UnivariateML.Gamma.digamma u) u :=
  (((hasDerivAt_Gamma_of_pos hu).log (Gamma_pos_of_pos hu).ne').differentiableAt).hasDerivAt

private theorem j6_log_gamma_ratio_strict :
    StrictMonoOn (fun t : ℝ ↦ log (normalizer (3*t)) - 3*log (normalizer t)) (Ioi 0) := by
  let f (t : ℝ) := log (normalizer (3*t)) - 3*log (normalizer t)
  have hd (t : ℝ) (ht : 0 < t) :
      HasDerivAt f
        (3 * (UnivariateML.Gamma.digamma (1+3*t) - UnivariateML.Gamma.digamma (1+t))) t := by
    have h₁ := (j6_log_gamma_deriv (show 0 < 1+t by positivity)).comp t
      ((hasDerivAt_id t).const_add (1 : ℝ))
    have h₃ := (j6_log_gamma_deriv (show 0 < 1+3*t by positivity)).comp t
      (((hasDerivAt_id t).const_mul (3 : ℝ)).const_add 1)
    convert h₃.sub (h₁.const_mul (3 : ℝ)) using 1
    · funext u
      simp only [f, normalizer, Function.comp_apply, Pi.sub_apply, id_eq]
    · ring
  apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
    (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
  intro t ht
  have ht' : 0 < t := interior_subset ht
  rw [(hd t ht').deriv]
  have h := UnivariateML.Gamma.scoreGap_strictAnti
    (show 1+t ∈ Ioi (0 : ℝ) by exact add_pos one_pos ht')
    (show 1+3*t ∈ Ioi (0 : ℝ) by exact add_pos one_pos (mul_pos (by norm_num) ht'))
    (show 1+t < 1+3*t by linarith)
  unfold UnivariateML.Gamma.scoreGap at h
  have hl := log_lt_log (show 0 < 1+t by positivity) (show 1+t < 1+3*t by linarith)
  linarith

private theorem j6_norm_at_one : normalizer 1 = 1 := by
  norm_num [normalizer, Gamma_two]

private theorem j6_norm_at_two : normalizer 2 = 2 := by
  rw [normalizer, add_comm]
  exact_mod_cast (Gamma_nat_eq_factorial 2)

private theorem j6_norm_at_three : normalizer 3 = 6 := by
  rw [normalizer, add_comm]
  norm_num [Nat.factorial]

private theorem j6_peak_bound {t z : ℝ} (ht : 0 < t) (ht' : t ≤ 1) (hz : z ∈ Icc (-1) 1) :
    dispersion t z ≤ 2 * normalizer t := by
  have h₁ : 0 < normalizer t := Gamma_pos_of_pos (show 0 < 1+t by positivity)
  have h₂ : 0 < normalizer (2*t) := Gamma_pos_of_pos (show 0 < 1+2*t by positivity)
  have h₃ : 0 < normalizer (3*t) := Gamma_pos_of_pos (show 0 < 1+3*t by positivity)
  have hA : normalizer (3*t) ≤ 6 * normalizer t ^ 3 := by
    apply (log_le_log_iff h₃ (by positivity)).mp
    rw [log_mul (by norm_num : (6 : ℝ) ≠ 0) (pow_ne_zero _ h₁.ne'), log_pow]
    have h := j6_log_gamma_ratio_strict.monotoneOn ht
      (show (1 : ℝ) ∈ Ioi 0 from zero_lt_one) ht'
    norm_num [j6_norm_at_one, j6_norm_at_three] at h
    push_cast
    linarith
  have hB : 2 * (normalizer t * normalizer (3*t)) ≤ 3 * normalizer (2*t)^2 := by
    apply (log_le_log_iff (by positivity) (by positivity)).mp
    have h := SG3Uniform.gamma_spread_strict.monotoneOn ht
      (show (1 : ℝ) ∈ Ioi 0 from zero_lt_one) ht'
    change log (normalizer t) + log (normalizer (3*t)) - 2*log (normalizer (2*t)) ≤ _ at h
    have he : log (2 : ℝ) + log 6 = log 3 + 2*log 2 := by
      calc
        _ = log (2 * 6) := (log_mul (by norm_num) (by norm_num)).symm
        _ = log (3 * (2:ℝ)^2) := by norm_num
        _ = _ := by rw [log_mul (by norm_num) (by norm_num), log_pow]; norm_num
    rw [log_mul (by norm_num : (2 : ℝ) ≠ 0) (mul_ne_zero h₁.ne' h₃.ne'),
      log_mul h₁.ne' h₃.ne', log_mul (by norm_num : (3 : ℝ) ≠ 0)
        (pow_ne_zero _ h₂.ne'), log_pow]
    change _ ≤ log (normalizer 1) + log (normalizer (3*1)) -
      2*log (normalizer (2*1)) at h
    norm_num [j6_norm_at_one, j6_norm_at_two, j6_norm_at_three] at h
    push_cast
    linarith
  have hB' : 3 * moment 3 t - 4 * (moment 2 t)^2 ≤ moment 3 t := by
    change 3 * (normalizer (3*t) / (3 * normalizer t)) -
      4 * (normalizer (2*t) / (2 * normalizer t))^2 ≤
        normalizer (3*t) / (3 * normalizer t)
    have hp : 0 < 3 * normalizer t ^ 2 := by positivity
    apply (mul_le_mul_iff_right₀ hp).mp
    field_simp [h₁.ne']
    rw [mul_comm t 2]
    nlinarith
  have hA' : moment 3 t ≤ 2 * normalizer t ^ 2 := by
    change normalizer (3*t) / (3 * normalizer t) ≤ 2 * normalizer t ^ 2
    apply (div_le_iff₀ (by positivity)).mpr
    nlinarith
  have hz' : z^2 ≤ 1 := by
    have hleft : 0 ≤ z + 1 := by linarith [hz.1]
    have hright : 0 ≤ 1 - z := sub_nonneg.mpr hz.2
    nlinarith [mul_nonneg hleft hright]
  have hm : 0 ≤ moment 3 t := div_nonneg h₃.le (by positivity)
  have hd : moment 3 t + (3 * moment 3 t - 4 * (moment 2 t)^2) * z^2 ≤
      (2 * normalizer t)^2 := by
    calc
      _ ≤ moment 3 t + moment 3 t * z^2 :=
        add_le_add le_rfl (mul_le_mul_of_nonneg_right hB' (sq_nonneg z))
      _ ≤ moment 3 t + moment 3 t :=
        add_le_add le_rfl (mul_le_of_le_one_right hm hz')
      _ ≤ _ := by nlinarith
  unfold dispersion
  simpa only [sqrt_sq (show 0 ≤ 2 * normalizer t by positivity)] using sqrt_le_sqrt hd

private theorem j6_laplace_width (σ : ℝ) :
    sdWidth σ 1 1 = σ ∧ sdWidth σ 1 (-1) = σ := by
  have h (z : ℝ) (hz : z^2 = 1) : dispersion 1 z = 2 := by
    unfold dispersion
    rw [hz]
    change sqrt (normalizer (3*1)/(3*normalizer 1) +
      (3*(normalizer (3*1)/(3*normalizer 1)) -
      4*(normalizer (2*1)/(2*normalizer 1))^2)*1) = 2
    norm_num [j6_norm_at_one, j6_norm_at_two, j6_norm_at_three, show (4 : ℝ) = 2^2 by norm_num]
  exact ⟨by simp [sdWidth, h 1 (by norm_num)], by simp [sdWidth, h (-1) (by norm_num)]⟩

private theorem j6_constants_half_laplace {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ c : ℝ} (hσ : 0 < σ) (hx : ∀ i, x i = c) :
    IsLUB (value x '' domain σ) (σ⁻¹ ^ n) ∧
    ¬ (∃ p ∈ domain σ, IsMaxOn (value x) (domain σ) p) ∧
    ∃ p : ℕ → Chart, (∀ j, p j ∈ domain σ) ∧
      Tendsto (value x ∘ p) atTop (𝓝 (σ⁻¹ ^ n)) ∧
      Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 (c,σ,1,1)) ∧
      Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 (c,σ,1,-1)) := by
  classical
  let u : Chart := (c,σ,1,1)
  let v : Chart := (c,σ,1,-1)
  let i : Fin n := ⟨0, hn⟩
  have hi (k : Fin n) : x k ∈ Icc (x i) (x i) := by simp [hx]
  have hu : u ∈ limitDomain σ \ domain σ := by
    refine ⟨⟨⟨mem_univ _,hσ,by norm_num,by norm_num⟩,?_⟩, ?_⟩
    · exact (heldSd_width (p := u) zero_le_one).mpr (j6_laplace_width σ).1.symm
    · intro h
      exact (lt_irrefl (1 : ℝ)) h.1.2.2.2.2
  have hv : v ∈ limitDomain σ \ domain σ := by
    refine ⟨⟨⟨mem_univ _,hσ,by norm_num,by norm_num⟩,?_⟩, ?_⟩
    · exact (heldSd_width (p := v) zero_le_one).mpr (j6_laplace_width σ).2.symm
    · intro h
      exact (lt_irrefl (-1 : ℝ)) h.1.2.2.2.1
  let S := 2 * sqrt 3 * σ
  let A := count x (x i)
  let U := uniformHeight S (x i-x i) A A n
  have hpU : faceBound x U u = σ⁻¹ ^ n := by
    simp [faceBound, u, rightHalf, j6_norm_at_one, hx]
  have hpV : faceBound x U v = σ⁻¹ ^ n := by
    simp [faceBound, v, leftHalf, rightHalf, j6_norm_at_one, hx]
  obtain ⟨p, hp, hval, hpos, hneg⟩ := tied_winning_sequences x hσ hi hu hv
    (Or.inl one_ne_zero) (Or.inl one_ne_zero) (hpU.trans hpV.symm)
    (hpU.symm ▸ pow_pos (inv_pos.mpr hσ) _)
  rw [hpU] at hval
  refine ⟨⟨?_, ?_⟩, constants_no_max hn x hσ hx, p, hp, hval, hpos, hneg⟩
  · rintro _ ⟨q, hq, rfl⟩
    let t := q.2.2.1
    let z := q.2.2.2
    have ht : t ∈ Ioc (0 : ℝ) 1 := hq.1.2.2.1
    have hz : z ∈ Ioo (-1 : ℝ) 1 := hq.1.2.2.2
    have hw := (heldSd_width (p := q) ht.1.le).mp hq.2
    have hΓ : 0 < normalizer t := Gamma_pos_of_pos (add_pos one_pos ht.1)
    have he : σ ≤ q.2.1 * normalizer t := by
      rw [hw, sdWidth, div_mul_eq_mul_div]
      apply (le_div_iff₀ (dispersion_pos ht.1.le z)).mpr
      have := mul_le_mul_of_nonneg_left (j6_peak_bound ht.1 ht.2 ⟨hz.1.le,hz.2.le⟩) hσ.le
      linarith
    have hbound := pow_le_pow_left₀ (inv_nonneg.mpr (mul_pos hq.1.2.1 hΓ).le)
      ((inv_le_inv₀ (mul_pos hq.1.2.1 hΓ) hσ).mpr he) n
    exact (mul_le_of_le_one_right (pow_nonneg (inv_nonneg.mpr (mul_pos hq.1.2.1 hΓ).le) _)
      (exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg fun j _ ↦
        rpow_nonneg (ratio_nonneg hq.1.2.1 hz) _)))).trans hbound
  · intro b hb
    exact le_of_tendsto hval (Eventually.of_forall fun k ↦ hb (mem_image_of_mem _ (hp k)))

/-- Atlas sged / sd / failure. The boundary comparison and cluster
classification include a single sequence realizing two tied winning faces. -/
theorem j6_heldSd_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    (∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let S := 2*sqrt 3*σ
      let a := count x (x i)
      let b := count x (x j)
      let U := uniformHeight S (x j-x i) a b n
      let D := domain σ
      let C := limitDomain σ
      let E := faceBound x U
      let f := value x
      let F := sSup (SG4Envelope.faceHeights D C E)
      (IsLUB (SG4Envelope.faceHeights D C E) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) q, Tendsto p atTop (𝓝 q) →
          (∀ k, p k ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) →
          q ∈ C \ D ∧ E q = F ∧
            ((0 < q.2.2.1 ∧ ((q.2.2.2 = 1 ∧ q.1 = x i) ∨ (q.2.2.2 = -1 ∧ q.1 = x j))) ∨
              (x j-x i = S ∧
                ((q = (x i,S,0,1) ∧ b ≤ a) ∨ (q = (x j,S,0,-1) ∧ a ≤ b)))))) ∧
        (∀ {u v : Chart}, u ∈ C \ D → v ∈ C \ D →
          (∀ q ∈ ({u, v} : Set Chart), q.2.2.1 ≠ 0 ∨
            (x j-x i = S ∧ ((q = (x i,S,0,1) ∧ b ≤ a) ∨
              (q = (x j,S,0,-1) ∧ a ≤ b)))) →
          E u = F → E v = F → IsLUB (value x '' D) F →
          ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
            Tendsto (value x ∘ p) atTop (𝓝 F) ∧
            Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 u) ∧
            Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 v))) ∧
    (∀ c : ℝ, (∀ i, x i = c) →
      IsLUB (value x '' domain σ) (σ⁻¹ ^ n) ∧
      ¬ (∃ p ∈ domain σ, IsMaxOn (value x) (domain σ) p) ∧
      ∃ p : ℕ → Chart, (∀ j, p j ∈ domain σ) ∧
        Tendsto (value x ∘ p) atTop (𝓝 (σ⁻¹ ^ n)) ∧
        Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 (c,σ,1,1)) ∧
        Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 (c,σ,1,-1))) := by
  refine ⟨?_, fun _ hc ↦ j6_constants_half_laplace hn x hσ hc⟩
  obtain ⟨i, j, hx, h⟩ := criterion_failure hn x hσ
  refine ⟨i, j, hx, h, ?_⟩
  intro u v hu hv good hU hV hF
  let p : Chart := (0, sdWidth σ 1 0, 1, 0)
  have hf : p ∈ finite :=
    ⟨mem_univ _, sdWidth_pos hσ zero_le_one _, by norm_num, by norm_num⟩
  have hpD : p ∈ domain σ := ⟨hf, (heldSd_width (p := p) zero_le_one).mpr rfl⟩
  have hp := j6_sged_height_pos hpD hf hF
  simpa only [hU] using tied_winning_sequences x hσ hx hu hv
    (good u (by simp)) (good v (by simp)) (hU.trans hV.symm) (hU.symm ▸ hp)

end UnivariateML.SG4HeldSd

namespace UnivariateML.SG4TwoLevel

open SG4Chart
open SG4HeldSdSkew (count)

/-- Atlas sged / all free / failure. The boundary comparison and cluster
classification include a single sequence realizing two tied winning faces. -/
theorem j6_allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let E := SG4FreeWidth.face x
    let F := sSup (SG4Envelope.faceHeights D C E)
    (((∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (value x) D p) ∨
    ((∃ i j, x i ≠ x j) ∧
      ((¬ ∃ p ∈ D, IsMaxOn (value x) D p) →
        IsLUB (value x '' D) F ∧
          ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F))) ∧
    ∀ i j : Fin n, x i < x j → (∀ k, x k = x i ∨ x k = x j) →
      let R := x j-x i
      let a := count x (x i)
      let d := count x (x j)
      let m := min a d/(n : ℝ)
      let U := profileHeight n R m 0
      let H := profileHeight n R m 1
      IsLUB (value x '' D) (max U H) ∧ (∀ p ∈ D, value x p < max U H) ∧
        (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m) ∧
        ∀ (p : ℕ → Chart) b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (value x ∘ p) atTop (𝓝 (max U H)) →
          ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
            ∀ k, x k ∈ SG4FreeWidth.support b) ∧
          ((m < exp (-1)) → b.2.2.1 = 1 ∧
            ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d)))) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        E a = F → E b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b)) := by
  intro D C E F
  refine ⟨allFree_failure hn x, ?_⟩
  intro a b ha hb hA hB hF
  let p : Chart := (0, 1, 1, 0)
  have hf : p ∈ finite := by norm_num [p, finite]
  have hpD : p ∈ D := ⟨hf, by simp [SG4FreeWidth.condition]⟩
  have hp := j6_sged_height_pos hpD hf hF
  have hA' : SG4FreeWidth.face x a = F := hA
  simpa only [hA'] using SG4FreeWidth.tied_face_sequences x (μ := none) ha hb
    (hA.trans hB.symm) (hp.trans_eq hA.symm)

end UnivariateML.SG4TwoLevel

end
