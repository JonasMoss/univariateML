module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
public import UnivariateML.Family.AE4SN
public import UnivariateML.Family.JoinsSN
public import UnivariateML.Family.LocScaleSN

set_option linter.style.header false

/-! Fixed-count skew-normal comparisons.

## Deviations

The exact reflected witness samples are treated in `AE15SN.all_free` and
`AE15SN.held_omega`. General stationary-list finiteness remains open. The
held-scale theorem separates both moving half-normal heights off a null set.
The all-free face separation remains open.
-/

@[expose] public section

open Set Filter MeasureTheory Real ContinuousLinearMap
open scoped Topology
open UnivariateML.SkewLSGaussian (cdf_lt_one cdf_hasDerivAt cdf_zero cdf_strictLogConcave)
open UnivariateML.AE5Lomax (expanded)
open UnivariateML.SkewLSGaussian (φ Φ phi_pos phi_formula cdf_pos)

namespace UnivariateML.AE6SN

noncomputable section

variable {n : ℕ}

private theorem physical_eq (w : Fin n → ℕ) (x : Fin n → ℝ) (m a : ℝ) {s : ℝ} (hs : 0 < s) :
    SkewLSSN.logLik a (expanded w x) (m, s) =
      AE4SN.logLik w m s a x + (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (2 * φ 0) := by
  have hh := AE6Counts.sum_expanded w x
    (fun t ↦ -log s - ((t - m) / s)^2/2 + log (Φ (a * ((t - m) / s))))
  unfold AE4SN.logLik SkewLSSN.logLik
  rw [← hh]
  have hc : (∑ _ : Fin (Fintype.card (Σ i, Fin (w i))), log (2 * φ 0)) =
      (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (2 * φ 0) := by simp [nsmul_eq_mul]
  rw [← hc, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  let t := (expanded w x i - m) / s
  change log ((2 * φ t / s) * Φ (a * t)) = _
  have hφ : φ t = φ 0 * exp (-(t^2/2)) := by simp [phi_formula]
  have hC : 2 * φ 0 ≠ 0 := (mul_pos two_pos (phi_pos 0)).ne'
  rw [hφ, ← mul_assoc,
    log_mul (div_ne_zero (mul_ne_zero hC (exp_pos _).ne') hs.ne')
      (cdf_pos _).ne',
    log_div (mul_ne_zero hC (exp_pos _).ne') hs.ne',
    log_mul hC (exp_pos _).ne', log_exp]
  change log (2 * φ 0) + -(t ^ 2 / 2) - log s + log (Φ (a * t)) =
    -log s - t ^ 2 / 2 + log (Φ (a * t)) + log (2 * φ 0)
  ring

private def encode (p : ℝ × LocationScale.inverseDomain) : Fin 3 → ℝ :=
  let r := LocationScale.inverseEquiv.symm p.2
  ![r.val.1, r.val.2, p.1]

private def decode (q : Fin 3 → ℝ) (hq : q ∈ AE4SN.domain fun r ↦ r 1) :
    ℝ × LocationScale.inverseDomain :=
  (q 2, LocationScale.inverseEquiv ⟨(q 0, q 1), mem_univ _, hq⟩)

private theorem decode_encode (p : ℝ × LocationScale.inverseDomain) :
    decode (encode p) (LocationScale.inverseEquiv.symm p.2).property.2 = p := by
  exact Prod.ext rfl (LocationScale.inverseEquiv.apply_symm_apply p.2)

private theorem encode_decode (q : Fin 3 → ℝ) (hq : q ∈ AE4SN.domain fun r ↦ r 1) :
    encode (decode q hq) = q := by
  simp only [encode, decode, Equiv.symm_apply_apply]
  funext i
  fin_cases i <;> rfl

/-- The all-free finite maximum exists exactly when a finite fit reaches
both moving half-normal heights on nonconstant data. It is unique almost
everywhere on fixed-count charts with seven or more free levels. -/
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ x : Fin n → ℝ,
      let z := expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let B := max (FinishSN.face z (z i)) (FinishSN.face z (z j))
        ((∃ p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧ ∃ p, B ≤ L p) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (range L)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p, IsMaxOn L univ p) ↔ ∀ p, L p < B) ∧
          ((¬ ∃ p, IsMaxOn L univ p) → IsLUB (range L) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        ((∃! p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧
          ∃ p, max (FinishSN.face z (z i)) (FinishSN.face z (z j)) ≤ L p)) := by
  constructor
  · intro x z L i j hi hj B
    have hc := JoinsSN.all_free_criterion z i j hi hj
    refine ⟨hc.trans (and_congr_right fun _ ↦ ?_), JoinsSN.all_free_failure z i j hi hj⟩
    exact ⟨fun ⟨a, p, h⟩ ↦ ⟨(a, p), h⟩, fun ⟨p, h⟩ ↦ ⟨p.1, p.2, h⟩⟩
  intro hseven
  filter_upwards [AE4SN.all_free_ae_unique w hw hseven] with x hu z L i j hi hj
  have hL (p : ℝ × LocationScale.inverseDomain) :
      L p = AE4SN.logLik w (encode p 0) (encode p 1) (encode p 2) x +
        (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (2 * φ 0) := by
    let e := LocationScale.inverseEquiv
    have hh := FinishSN.objective_transfer z p.1 (e.symm p.2)
    have h : L p = SkewLSSN.logLik p.1 z (e.symm p.2) := by
      simpa only [L, e, Equiv.apply_symm_apply] using hh
    exact h.trans (physical_eq w x _ _ (e.symm p.2).property.2)
  have ht (p : ℝ × LocationScale.inverseDomain) (hp : IsMaxOn L univ p) :
      IsMaxOn (fun q : Fin 3 → ℝ ↦ AE4SN.logLik w (q 0) (q 1) (q 2) x)
        (AE4SN.domain (fun q ↦ q 1)) (encode p) := by
    intro q hq
    have h := isMaxOn_iff.mp hp (decode q hq) (mem_univ _)
    rw [hL, hL, encode_decode] at h
    exact (add_le_add_iff_right _).mp h
  have hs := AE6Counts.existsUnique_iff_exists (R := fun p ↦ IsMaxOn L univ p) (fun p q hp hq ↦ by
    have h := hu _ (LocationScale.inverseEquiv.symm p.2).property.2
      _ (LocationScale.inverseEquiv.symm q.2).property.2 (ht p hp) (ht q hq)
    apply Prod.ext (congrFun h 2)
    apply LocationScale.inverseEquiv.symm.injective
    apply Subtype.ext
    exact Prod.ext (congrFun h 0) (congrFun h 1))
  exact hs.trans ((JoinsSN.all_free_criterion z i j hi hj).trans
    (and_congr_right fun _ ↦ ⟨fun ⟨a, p, h⟩ ↦ ⟨(a, p), h⟩, fun ⟨p, h⟩ ↦ ⟨p.1, p.2, h⟩⟩))

private def base (x : Fin n → ℝ) (s m : ℝ) : ℝ :=
  ∑ i, (log (2 * φ 0 / s) - ((x i - m) / s)^2 / 2)

private theorem base_eq_log_face (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) (m : ℝ) :
    base x s m = log (SkewLSSN.halfNormalEnvelope x m s) := by
  unfold base SkewLSSN.halfNormalEnvelope
  rw [Real.log_prod (fun j _ ↦ (div_pos (mul_pos two_pos (phi_pos _)) hs).ne')]
  apply Finset.sum_congr rfl
  intro j _
  let t := (x j - m) / s
  change log (2 * φ 0 / s) - t^2 / 2 = log (2 * φ t / s)
  have hφ : φ t = φ 0 * exp (-(t^2/2)) := by simp [phi_formula]
  have he : 2 * (φ 0 * exp (-(t^2/2))) / s = (2 * φ 0 / s) * exp (-(t^2/2)) := by ring
  rw [hφ, he, log_mul (div_pos (mul_pos two_pos (phi_pos _)) hs).ne' (exp_pos _).ne', log_exp]
  ring

private theorem split_logLik (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) (m a : ℝ) :
    SkewLSSN.logLik a x (m, s) = base x s m + ∑ j, log (Φ (a * ((x j - m) / s))) := by
  unfold SkewLSSN.logLik SkewLSSN.density
  simp_rw [log_mul (div_pos (mul_pos two_pos (phi_pos _)) hs).ne' (cdf_pos _).ne']
  rw [Finset.sum_add_distrib, base_eq_log_face x hs m]
  congr 1
  unfold SkewLSSN.halfNormalEnvelope
  rw [Real.log_prod (fun j _ ↦ (div_pos (mul_pos two_pos (phi_pos _)) hs).ne')]

private theorem base_shift (x : Fin n → ℝ) (s c t : ℝ) :
    base x s (c + t) = base x s c +
      (∑ j, (x j - c)) * t / s^2 - (n : ℝ) * t^2 / (2 * s^2) := by
  let u := fun j ↦ log (2 * φ 0 / s) - ((x j - c) / s)^2 / 2
  let v := fun j ↦ (x j - c) * (t / s^2) - t^2 / (2 * s^2)
  have he (j : Fin n) :
      log (2 * φ 0 / s) - ((x j - (c + t)) / s)^2 / 2 = u j + v j := by
    unfold u v
    ring
  change (∑ j, _) = (∑ j, u j) + (∑ j, (x j - c)) * t / s^2 - (n : ℝ) * t^2 / (2 * s^2)
  simp only [he, Finset.sum_add_distrib, v, Finset.sum_sub_distrib, ← Finset.sum_mul,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  ring

private theorem tangent {z : ℝ} (hz : z ≤ 0) :
    log (Φ z) ≤ log (1/2) + (φ 0 / Φ 0) * z := by
  rcases eq_or_lt_of_le hz with rfl | hz
  · simp [cdf_zero]
  have hd : HasDerivAt (fun t ↦ -log (Φ t)) (-(φ 0 / Φ 0)) 0 :=
    ((cdf_hasDerivAt 0).log (cdf_pos _).ne').neg
  have h := cdf_strictLogConcave.concaveOn.neg.slope_le_of_hasDerivAt
    (mem_univ z) (mem_univ 0) hz hd
  rw [slope_def_field] at h
  change (-log (Φ 0) - -log (Φ z)) / (0-z) ≤ -(φ 0 / Φ 0) at h
  have hh := (div_le_iff₀ (sub_pos.mpr hz)).mp h
  rw [cdf_zero] at hh ⊢
  linarith only [hh]

private theorem right_tail (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (i : Fin n) (hi : ∀ j, x i ≤ x j) :
    ∃ A > 0, ∀ a ≥ A, ∀ m, SkewLSSN.logLik a x (m, s) < base x s (x i) := by
  let c := x i
  let R := φ 0 / Φ 0
  let D := ∑ j, (x j - c)
  have hR : 0 < R := div_pos (phi_pos _) (cdf_pos _)
  have hD : 0 ≤ D := Finset.sum_nonneg fun j _ ↦ sub_nonneg.mpr (hi j)
  have hss : 0 < s^2 := sq_pos_of_pos hs
  refine ⟨max 1 (D / s / R), zero_lt_one.trans_le (le_max_left _ _), ?_⟩
  intro a ha m
  let t := m - c
  have hm : c + t = m := by dsimp [t]; ring
  have hshift := base_shift x s c t
  rw [hm] at hshift
  rw [split_logLik x hs, hshift]
  have ha' : 0 ≤ a := zero_le_one.trans ((le_max_left _ _).trans ha)
  have hsq : 0 ≤ (n : ℝ) * t^2 / (2 * s^2) := by positivity
  rcases le_or_gt t 0 with ht | ht
  · have ht' : D * t / s^2 ≤ 0 :=
      div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos hD ht) hss.le
    let : Nonempty (Fin n) := ⟨i⟩
    have hlog : (∑ j, log (Φ (a * ((x j - m) / s)))) < 0 :=
      Finset.sum_neg (s := Finset.univ) (fun j _ ↦ log_neg (cdf_pos _) (cdf_lt_one _))
        Finset.univ_nonempty
    linarith
  · have hsum : (∑ j, log (Φ (a * ((x j - m) / s)))) ≤ log (Φ (-(a * t / s))) := by
      rw [← Finset.sum_erase_add _ _ (Finset.mem_univ i)]
      have he : a * ((x i - m) / s) = -(a * t / s) := by dsimp [t, c]; ring
      rw [he]
      exact add_le_of_nonpos_left (Finset.sum_nonpos fun _ _ ↦
        log_nonpos (cdf_pos _).le (cdf_lt_one _).le)
    have htangent := tangent (show -(a * t / s) ≤ 0 by
      exact neg_nonpos.mpr (div_nonneg (mul_nonneg ha' ht.le) hs.le))
    have hAD : D / s ≤ R * a := by
      simpa only [mul_comm a R] using (div_le_iff₀ hR).mp ((le_max_right _ _).trans ha)
    have hgain : D * t / s^2 ≤ R * (a * t / s) := by
      calc
        _ = (D / s) * (t / s) := by ring
        _ ≤ (R * a) * (t / s) := mul_le_mul_of_nonneg_right hAD (div_nonneg ht.le hs.le)
        _ = _ := by ring
    have hneg := log_neg (by norm_num : 0 < (1/2 : ℝ)) (by norm_num : (1/2 : ℝ) < 1)
    linarith

private theorem left_tail (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (i : Fin n) (hi : ∀ j, x j ≤ x i) :
    ∃ A > 0, ∀ a ≤ -A, ∀ m, SkewLSSN.logLik a x (m, s) < base x s (x i) := by
  obtain ⟨A, hA, h⟩ := right_tail (fun j ↦ -x j) hs i (fun j ↦ neg_le_neg (hi j))
  refine ⟨A, hA, fun a ha m ↦ ?_⟩
  have hh := h (-a) (by linarith) (-m)
  rw [split_logLik _ hs] at hh ⊢
  unfold base at hh ⊢
  simp only [show ∀ j, (-x j - -m) / s = -((x j - m) / s) by intro j; ring,
    show ∀ j, (-x j - -x i) / s = -((x j - x i) / s) by intro j; ring,
    neg_sq, neg_mul_neg] at hh
  exact hh

private theorem log_prod_density (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) (m a : ℝ) :
    SkewLSSN.logLik a x (m,s) = log (∏ j, SkewLSSN.density a m s (x j)) := by
  unfold SkewLSSN.logLik
  rw [log_prod (f := fun j ↦ SkewLSSN.density a m s (x j))
    (fun _ _ ↦ (mul_pos (div_pos (mul_pos two_pos (phi_pos _)) hs)
      (cdf_pos _)).ne')]

private theorem face_pos (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) (m : ℝ) :
    0 < SkewLSSN.halfNormalEnvelope x m s :=
  Finset.prod_pos (fun _ _ ↦ div_pos (mul_pos two_pos (phi_pos _)) hs)

private theorem held_scale_criterion (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (i j : Fin n) (hi : ∀ k, x i ≤ x k) (hj : ∀ k, x k ≤ x j) :
    let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 x (p.1, s)
    let F := max (base x s (x i)) (base x s (x j))
    ((∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
    ((¬ ∃ p, IsMaxOn L univ p) ↔ (∀ p, L p < F) ∧ IsLUB (range L) F) := by
  intro L F
  have hright : Tendsto (fun t : ℝ ↦ L (x i - t⁻¹, t^2)) atTop (𝓝 (base x s (x i))) := by
    rw [base_eq_log_face x hs]
    exact (((continuousAt_log (face_pos x hs (x i)).ne').tendsto.comp
      (SkewLSSN.right_moving_half_normal x hs hi))).congr
        (fun t ↦ (log_prod_density x hs (x i - t⁻¹) (t^2)).symm)
  have hleft : Tendsto (fun t : ℝ ↦ L (x j + t⁻¹, -(t^2))) atTop (𝓝 (base x s (x j))) := by
    rw [base_eq_log_face x hs]
    exact (((continuousAt_log (face_pos x hs (x j)).ne').tendsto.comp
      (SkewLSSN.left_moving_half_normal x hs hj))).congr
        (fun t ↦ (log_prod_density x hs (x j + t⁻¹) (-(t^2))).symm)
  have hbound {B : ℝ} (hB : B ∈ upperBounds (range L)) : F ≤ B := by
    exact max_le (le_of_tendsto hright (Eventually.of_forall fun _ ↦ hB (mem_range_self _)))
      (le_of_tendsto hleft (Eventually.of_forall fun _ ↦ hB (mem_range_self _)))
  have hc : (∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p := by
    constructor
    · rintro ⟨p, hp⟩
      exact ⟨p, hbound (by rintro _ ⟨q, rfl⟩; exact hp (mem_univ q))⟩
    · rintro ⟨p, hp⟩
      obtain ⟨A, _, hA⟩ := right_tail x hs i hi
      obtain ⟨B, _, hB⟩ := left_tail x hs j hj
      let C := (n : ℝ) * log (2 * φ 0 / s)
      let R := s * (2 * |C - F| + 1)
      let box := Icc (x i - R) (x i + R) ×ˢ Icc (-B) A
      have contain (q : ℝ × ℝ) (hq : F ≤ L q) : q ∈ box := by
        refine ⟨?_, ⟨?_, ?_⟩⟩
        · let z := (x i - q.1) / s
          have hnonpos : (∑ j, log (Φ (q.2 * ((x j - q.1) / s)))) ≤ 0 :=
            Finset.sum_nonpos fun _ _ ↦ log_nonpos (cdf_pos _).le (cdf_lt_one _).le
          have hsquares : z^2 ≤ ∑ j, ((x j - q.1) / s)^2 :=
            Finset.single_le_sum (fun j _ ↦ sq_nonneg ((x j - q.1) / s)) (Finset.mem_univ i)
          have hform : L q = C - (∑ j, ((x j - q.1) / s)^2) / 2 +
              ∑ j, log (Φ (q.2 * ((x j - q.1) / s))) := by
            change SkewLSSN.logLik q.2 x (q.1, s) = _
            rw [split_logLik _ hs]
            simp only [base, C, Finset.sum_sub_distrib, Finset.sum_div, Finset.sum_const,
              Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
          have hz : |z| ≤ 2 * |C - F| + 1 := by
            have hsq : z^2 ≤ 2 * (C - F) := by linarith
            have ht : |z| ≤ z^2 + 1 := by nlinarith [sq_nonneg (|z| - 1), sq_abs z]
            linarith [le_abs_self (C - F)]
          have he : |x i - q.1| ≤ R := by
            have h := (div_le_iff₀ hs).mp (show |x i - q.1| / s ≤ 2 * |C - F| + 1 by
              simpa only [z, abs_div, abs_of_pos hs] using hz)
            simpa only [R, mul_comm s] using h
          obtain ⟨h₁, h₂⟩ := abs_le.mp he
          exact ⟨by linarith, by linarith⟩
        · by_contra! hv
          exact ((hB q.2 hv.le q.1).trans_le (le_max_right _ _)).not_ge hq
        · by_contra! hv
          exact ((hA q.2 hv.le q.1).trans_le (le_max_left _ _)).not_ge hq
      have hcont : Continuous L := by
        have he (q : ℝ × ℝ) : L q = base x s q.1 + ∑ j, log (Φ (q.2 * ((x j - q.1) / s))) :=
          split_logLik _ hs _ _
        simp only [funext he]
        apply Continuous.add
        · unfold base
          exact continuous_finsetSum _ (fun j _ ↦ by fun_prop)
        · apply continuous_finsetSum
          intro j _
          exact ((SkewLSGaussian.cdf_continuous.comp (by fun_prop)).log
            (fun _ ↦ (cdf_pos _).ne'))
      obtain ⟨q, hq, hm⟩ := (isCompact_Icc.prod isCompact_Icc : IsCompact box).exists_isMaxOn
        ⟨p, contain p hp⟩ hcont.continuousOn
      refine ⟨q, fun r _ ↦ ?_⟩
      by_cases hr : F ≤ L r
      · exact hm (contain r hr)
      · exact (le_of_not_ge hr).trans (hp.trans (hm (contain p hp)))
  refine ⟨hc, ?_⟩
  rw [hc]
  constructor
  · intro hn
    have hlt (p : ℝ × ℝ) : L p < F := lt_of_not_ge (fun h ↦ hn ⟨p, h⟩)
    exact ⟨hlt, ⟨by rintro _ ⟨p, rfl⟩; exact (hlt p).le, fun _ ↦ hbound⟩⟩
  · rintro ⟨h, _⟩ ⟨p, hp⟩
    exact (h p).not_ge hp

private def snScore (s : ℝ) (p : ℝ × ℝ) (t : ℝ) : ℝ :=
  -(t - p.1) / s^2 + p.2 / s * (φ (p.2 * ((t - p.1) / s)) / Φ (p.2 * ((t - p.1) / s)))

private theorem snScore_correct (s : ℝ) (p : ℝ × ℝ) (t : ℝ) :
    HasDerivAt (fun v ↦ -log s - ((v - p.1) / s)^2/2 + log (Φ (p.2 * ((v - p.1) / s))))
      (snScore s p t) t := by
  have hz := ((hasDerivAt_id t).sub_const p.1).div_const s
  have hw := hz.const_mul p.2
  have h := ((hz.pow 2).div_const 2).const_sub (-log s) |>.add
    (((cdf_hasDerivAt _).log (cdf_pos _).ne').comp t hw)
  convert h using 1
  · rfl
  · simp [snScore, div_eq_mul_inv]
    ring

private def heldFace (w : Fin n → ℕ) (s : ℝ) (i : Fin n) (x : Fin n → ℝ) :=
  ∑ j, (w j : ℝ) * (-log s - ((x j - x i) / s)^2 / 2)

private theorem heldFace_eq (w : Fin n → ℕ) (x : Fin n → ℝ) (i : Fin n)
    {s : ℝ} (hs : 0 < s) :
    base (expanded w x) s (x i) =
      heldFace w s i x + (Fintype.card (Σ j, Fin (w j)) : ℝ) * log (2 * φ 0) := by
  unfold base heldFace
  have hc : ∑ _ : Fin (Fintype.card (Σ j, Fin (w j))), log (2 * φ 0) =
      (Fintype.card (Σ j, Fin (w j)) : ℝ) * log (2 * φ 0) := by simp [nsmul_eq_mul]
  rw [← hc, ← AE6Counts.sum_expanded w x
    (fun t ↦ -log s - ((t - x i) / s)^2/2), ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  rw [log_div (mul_pos two_pos (phi_pos 0)).ne' hs.ne']
  ring

private theorem ratio_strictAnti : StrictAnti (fun t : ℝ ↦ φ t / Φ t) := by
  have hd (t : ℝ) : HasDerivAt (fun z ↦ log (Φ z)) (φ t / Φ t) t :=
    (cdf_hasDerivAt t).log (cdf_pos t).ne'
  have h := cdf_strictLogConcave.strictAntiOn_deriv (fun t _ ↦ (hd t).differentiableAt)
  intro u v huv
  simpa only [(hd u).deriv, (hd v).deriv] using h (mem_univ u) (mem_univ v) huv

private theorem ae_heldFace_ne (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {s : ℝ} (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x → ∀ i : Fin n, ∀ p : ℝ × ℝ,
      IsMaxOn (fun q : ℝ × ℝ ↦ AE4SN.logLik w q.1 s q.2 x) univ p →
      AE4SN.logLik w p.1 s p.2 x ≠ heldFace w s i x := by
  classical
  let E := Fin n → ℝ
  let P (j : Fin n) : E →L[ℝ] ℝ := ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin n ↦ ℝ) j
  let L (p : ℝ × ℝ) (x : E) := AE4SN.logLik w p.1 s p.2 x
  let D (p : ℝ × ℝ) (x : E) : E →L[ℝ] ℝ :=
    ∑ j, ((w j : ℝ) * snScore s p (x j)) • P j
  let G (i : Fin n) (x : E) : E →L[ℝ] ℝ :=
    ∑ j, ((w j : ℝ) * (-(x j - x i) / s^2)) •
      (P j - P i)
  have hc (j : Fin n) :
      Continuous (fun z : (ℝ × ℝ) × E ↦ Φ (z.1.2 * ((z.2 j - z.1.1) / s))) :=
    SkewLSGaussian.cdf_continuous.comp (by fun_prop)
  have hL : Continuous (fun z : (ℝ × ℝ) × E ↦ L z.1 z.2) := by
    unfold L AE4SN.logLik
    apply continuous_finsetSum
    intro j _
    exact continuous_const.mul ((by fun_prop : Continuous
      (fun z : (ℝ × ℝ) × E ↦ -log s - ((z.2 j - z.1.1) / s)^2/2)).add
        ((hc j).log (fun _ ↦ (cdf_pos _).ne')))
  have hD : Continuous (fun z : (ℝ × ℝ) × E ↦ D z.1 z.2) := by
    unfold D snScore
    apply continuous_finsetSum
    intro j _
    have hf : Continuous (fun z : (ℝ × ℝ) × E ↦ φ (z.1.2 * ((z.2 j - z.1.1) / s))) :=
      (continuous_iff_continuousAt.mpr fun t ↦ (AE4Gaussian.analyticAt_phi t).continuousAt).comp
        (by fun_prop)
    have hq := (by fun_prop : Continuous (fun z : (ℝ × ℝ) × E ↦ z.1.2 / s)).mul
      (hf.div (hc j) (fun _ ↦ (cdf_pos _).ne'))
    have hs' := (by fun_prop : Continuous
      (fun z : (ℝ × ℝ) × E ↦ -(z.2 j - z.1.1) / s^2)).add hq
    exact (continuous_const.mul hs').smul continuous_const
  have hd (p : ℝ × ℝ) (x : E) : HasFDerivAt (L p) (D p x) x := by
    unfold L AE4SN.logLik D
    apply HasFDerivAt.fun_sum
    intro j _
    have h := ((snScore_correct s p (x j)).const_mul (w j : ℝ)).comp_hasFDerivAt x
      ((P j).hasFDerivAt (x := x))
    exact h
  have hg (i : Fin n) (x : E) : HasFDerivAt (heldFace w s i) (G i x) x := by
    unfold heldFace G
    apply HasFDerivAt.fun_sum
    intro j _
    have h := (((hasDerivAt_id (x j - x i)).div_const s).pow 2).div_const 2
    have hh : HasDerivAt (fun t ↦ -log s - (t/s)^2/2) (-(x j - x i) / s^2) (x j - x i) := by
      convert h.const_sub (-log s) using 1
      · rfl
      · simp [div_eq_mul_inv]
        ring
    have hc' := (hh.const_mul (w j : ℝ)).comp_hasFDerivAt x
      ((P j - P i).hasFDerivAt (x := x))
    exact hc'
  have hcomparison (i : Fin n) :
      ∀ᵐ x : E ∂volume, ∀ p, IsMaxOn (fun q ↦ L q x) univ p →
        L p x = heldFace w s i x → D p x = G i x := by
    have hf : Continuous (fun z : Unit × E ↦ heldFace w s i z.2) := by
      unfold heldFace
      fun_prop
    have hG : Continuous (fun z : Unit × E ↦ G i z.2) := by
      unfold G
      fun_prop
    have he := AE6Compete.ae_cross_derivative (μ := volume)
      (S := (univ : Set ((ℝ × ℝ) × E))) (T := (univ : Set (Unit × E)))
      (K := fun _ ↦ heldFace w s i) (G := fun _ ↦ G i)
      isOpen_univ isOpen_univ hL.continuousOn hf.continuousOn hD.continuousOn hG.continuousOn
      (fun p x _ ↦ hd p x) (fun _ x _ ↦ hg i x)
    filter_upwards [he] with x hx p hp h
    exact hx p () ⟨mem_univ _, fun q _ ↦ hp (mem_univ q)⟩
      ⟨mem_univ _, fun _ _ ↦ le_rfl⟩ h
  filter_upwards [ae_all_iff.mpr hcomparison] with x hx hinj i p hp he
  have hh := hx i p hp he
  have hcoord (j : Fin n) (hj : j ≠ i) :
      snScore s p (x j) = -(x j - x i) / s^2 := by
    have h := congrArg (fun f : E →L[ℝ] ℝ ↦ f (Pi.single j 1)) hh
    have hP (k : Fin n) : P k (Pi.single j 1) = if k = j then 1 else 0 := by
      change (Pi.single j (1 : ℝ) : E) k = _
      simp [Pi.single_apply, eq_comm]
    have hPi : P i (Pi.single j 1) = 0 := by rw [hP]; simp [Ne.symm hj]
    simp only [D, G, sum_apply, smul_apply, sub_apply, smul_eq_mul, hPi, sub_zero, hP, mul_ite,
      mul_one, mul_zero, Finset.sum_ite_eq', Finset.mem_univ, ite_true] at h
    exact mul_left_cancel₀ (by exact_mod_cast (hw j).ne') h
  have hpair : ∃ j k : Fin n, j ≠ i ∧ k ≠ i ∧ j ≠ k := by
    let j₀ : Fin n := ⟨0, by omega⟩
    let j₁ : Fin n := ⟨1, by omega⟩
    let j₂ : Fin n := ⟨2, by omega⟩
    have h01 : j₀ ≠ j₁ := fun h ↦ by simpa [j₀, j₁] using congrArg Fin.val h
    have h02 : j₀ ≠ j₂ := fun h ↦ by simpa [j₀, j₂] using congrArg Fin.val h
    have h12 : j₁ ≠ j₂ := fun h ↦ by simpa [j₁, j₂] using congrArg Fin.val h
    by_cases h₀ : j₀ = i
    · exact ⟨j₁, j₂, h₀ ▸ h01.symm, h₀ ▸ h02.symm, h12⟩
    · by_cases h₁ : j₁ = i
      · exact ⟨j₀, j₂, h₀, h₁ ▸ h12.symm, h02⟩
      · exact ⟨j₀, j₁, h₀, h₁, h01⟩
  obtain ⟨j, k, hj, hk, hjk⟩ := hpair
  have hc' (l : Fin n) (hl : l ≠ i) :
      p.2 / s * (φ (p.2 * ((x l - p.1) / s)) / Φ (p.2 * ((x l - p.1) / s))) =
        (x i - p.1) / s^2 := by
    have h := hcoord l hl
    unfold snScore at h
    linear_combination h
  have ha : p.2 = 0 := by
    by_contra hne
    have h := mul_left_cancel₀ (div_ne_zero hne hs.ne') ((hc' j hj).trans (hc' k hk).symm)
    have harg := ratio_strictAnti.injective h
    have hxjk : x j = x k := by
      have h' := mul_left_cancel₀ hne harg
      linarith only [((div_left_inj₀ hs.ne').mp h')]
    exact hjk (hinj hxjk)
  have hm : p.1 = x i := by
    have h := hc' j hj
    rw [ha, zero_div, zero_mul, eq_comm, div_eq_zero_iff] at h
    exact (sub_eq_zero.mp (h.resolve_right (pow_ne_zero 2 hs.ne'))).symm
  have hlt : L p x < heldFace w s i x := by
    unfold L AE4SN.logLik heldFace
    rw [ha, hm]
    simp only [zero_mul]
    apply Finset.sum_lt_sum
    · intro j _
      exact mul_le_mul_of_nonneg_left (add_le_of_nonpos_right
        (log_nonpos (cdf_pos 0).le (cdf_lt_one 0).le)) (Nat.cast_nonneg _)
    · exact ⟨i, Finset.mem_univ _, mul_lt_mul_of_pos_left
        (add_lt_of_neg_right _ (log_neg (cdf_pos 0) (cdf_lt_one 0))) (Nat.cast_pos.mpr (hw _))⟩
  exact hlt.ne he

/-- At held scale the two half-normal benchmarks use that same scale at
the two sample extremes. The pointwise criterion includes constant data
and finite equality. At five free levels the finite maximizing set is
almost everywhere a singleton on the attained branch. -/
theorem held_omega (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) {s : ℝ} (hs : 0 < s) :
    (∀ x : Fin n → ℝ,
      let z := expanded w x
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope z (z i) s))
          (log (SkewLSSN.halfNormalEnvelope z (z j) s))
        ((∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
        ((¬ ∃ p, IsMaxOn L univ p) ↔ (∀ p, L p < F) ∧ IsLUB (range L) F)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded w x
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope z (z i) s))
          (log (SkewLSSN.halfNormalEnvelope z (z j) s))
        ((∃! p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
        (Function.Injective x → ∀ p, IsMaxOn L univ p → F < L p)) := by
  constructor
  · intro x z L i j hi hj F
    simpa only [base_eq_log_face z hs] using held_scale_criterion z hs i j hi hj
  intro hfive
  filter_upwards [AE4SN.held_omega_ae_unique w hw hfive hs, ae_heldFace_ne w hw hfive hs]
    with x hu hf z L i j hi hj F
  let e := finTwoArrowEquiv ℝ
  have hwinner (p : ℝ × ℝ) (hp : IsMaxOn L univ p) :
      IsMaxOn (fun q : ℝ × ℝ ↦ AE4SN.logLik w q.1 s q.2 x) univ p := by
    intro q _
    have h := isMaxOn_iff.mp hp q (mem_univ _)
    change SkewLSSN.logLik q.2 z (q.1, s) ≤ SkewLSSN.logLik p.2 z (p.1, s) at h
    rw [physical_eq w x _ _ hs, physical_eq w x _ _ hs] at h
    exact (add_le_add_iff_right _).mp h
  have ht (p : ℝ × ℝ) (hp : IsMaxOn L univ p) :
      IsMaxOn (fun q : Fin 2 → ℝ ↦ AE4SN.logLik w (q 0) s (q 1) x) univ (e.symm p) := by
    intro q _
    change AE4SN.logLik w (e q).1 s (e q).2 x ≤
      AE4SN.logLik w (e (e.symm p)).1 s (e (e.symm p)).2 x
    rw [Equiv.apply_symm_apply]
    exact hwinner p hp (mem_univ (e q))
  have hc : (∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p := by
    simpa only [base_eq_log_face z hs] using (held_scale_criterion z hs i j hi hj).1
  refine ⟨(AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    e.symm.injective (hu _ _ (ht p hp) (ht q hq)))).trans hc, ?_⟩
  intro hinj p hp
  obtain ⟨q, hq⟩ := hc.mp ⟨p, hp⟩
  have hle : F ≤ L p := hq.trans (hp (mem_univ q))
  have hne (r : Fin (Fintype.card (Σ t, Fin (w t)))) :
      L p ≠ log (SkewLSSN.halfNormalEnvelope z (z r) s) := by
    let u := ((Fintype.equivFin (Σ t, Fin (w t))).symm r).1
    have hb : z r = x u := rfl
    rw [← base_eq_log_face z hs, hb, heldFace_eq w x u hs]
    change SkewLSSN.logLik p.2 z (p.1, s) ≠ _
    rw [physical_eq w x _ _ hs]
    exact fun h ↦ hf hinj u p (hwinner p hp) (add_right_cancel h)
  exact max_lt (lt_of_le_of_ne ((le_max_left _ _).trans hle) (Ne.symm (hne i)))
    (lt_of_le_of_ne ((le_max_right _ _).trans hle) (Ne.symm (hne j)))

end

end UnivariateML.AE6SN

end
