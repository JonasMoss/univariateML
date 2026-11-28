module

public import UnivariateML.Family.SS3HeldShapeSkew
public import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv

set_option linter.style.header false

/-! # Separating the atom exponent from the Student product -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3Collapse

open TwoPieceStudent SS3HeldShapeSkew

noncomputable section

variable {n : ℕ}

def tailFactor (r u w q : ℝ) : ℝ :=
  let s := side w (r*u)
  (s^2 / (r^2+(s/u)^2))^((q+1)/2)

def tieFactor (r w q : ℝ) : ℝ := exp (-((q+1)/2) * loss w r)

def remnant (x : Fin n → ℝ) (y q w c u : ℝ) : ℝ :=
  exp (n * logPeak q) * ∏ i, if x i = y then tieFactor ((x i-c)*u) w q
    else tailFactor (x i-c) u w q

private theorem tailFactor_eq {r u w q : ℝ} (hu : 0 < u) (hw : w ∈ Ioo (0 : ℝ) 1) :
    tailFactor r u w q = exp ((q+1)*log u - (q+1)/2*loss w (r*u)) := by
  let s := side w (r*u)
  have hs : 0 < s := by
    unfold s side
    split
    · exact hw.1
    · exact sub_pos.mpr hw.2
  have hd : 0 < r^2+(s/u)^2 :=
    add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_pos (div_pos hs hu))
  unfold tailFactor
  change (s^2 / (r^2+(s/u)^2))^((q+1)/2) = _
  rw [rpow_def_of_pos (div_pos (sq_pos_of_pos hs) hd)]
  have he : s^2 / (r^2+(s/u)^2) = u^2 / (1+(r*u/s)^2) := by
    field_simp [hs.ne',hu.ne',hd.ne',show 1+(r*u/s)^2 ≠ 0 by positivity]
    ring
  rw [he, log_div (pow_ne_zero 2 hu.ne') (by positivity), log_pow]
  unfold loss
  congr 1
  push_cast
  ring

private theorem count_off (x : Fin n → ℝ) (y q : ℝ) :
    (n : ℝ) + TDist.exponent x y q =
      (q+1) * ((Finset.univ.filter (fun i ↦ x i ≠ y)).card : ℝ) := by
  have h : TDist.multiplicity x y + (Finset.univ.filter (fun i ↦ x i ≠ y)).card = n := by
    unfold TDist.multiplicity
    rw [Finset.card_filter_add_card_filter_not, Finset.card_univ, Fintype.card_fin]
  have h' : (TDist.multiplicity x y : ℝ) +
      ((Finset.univ.filter (fun i ↦ x i ≠ y)).card : ℝ) = n := by exact_mod_cast h
  unfold TDist.exponent
  nlinarith only [h', congrArg (q * ·) h']

/-- Exact joint product factorization about any possible concentration
point, including all ties and zero left or right counts. The shape can
vary, since the identity is pointwise in all parameters. -/
theorem factorization (x : Fin n → ℝ) (y q w c u : ℝ)
    (hu : 0 < u) (hw : w ∈ Ioo (0 : ℝ) 1) :
    value x q w (c,u) = exp (-TDist.exponent x y q * log u) * remnant x y q w c u := by
  classical
  let f (i : Fin n) := (if x i = y then 0 else (q+1)*log u) -
    (q+1)/2 * loss w ((x i-c)*u)
  have hi (i : Fin n) :
      (if x i = y then tieFactor ((x i-c)*u) w q else tailFactor (x i-c) u w q) = exp (f i) := by
    by_cases h : x i = y
    · simp only [h, ite_true, tieFactor, f]
      congr 1
      ring
    · simp only [h, ite_false, f, tailFactor_eq hu hw]
  have hs : ∑ i, (if x i = y then (0 : ℝ) else (q+1)*log u) =
      ((Finset.univ.filter (fun i ↦ x i ≠ y)).card : ℝ) * ((q+1)*log u) := by
    rw [← nsmul_eq_mul, ← Finset.sum_const, Finset.sum_filter]
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : x i = y <;> simp [h]
  unfold remnant value logLik
  simp only [hi]
  rw [← exp_sum, ← exp_add, ← exp_add]
  congr 1
  simp only [f, Finset.sum_sub_distrib, ← Finset.mul_sum, hs]
  have he := congrArg (fun a : ℝ ↦ a * log u) (count_off x y q)
  nlinarith only [he]

/-- Off the concentration point the normalized tail factors converge
jointly, including when the limiting observation-side fraction vanishes. -/
theorem tailFactor_limit {ι : Type*} {l : Filter ι} {r u w q : ι → ℝ} {d a b : ℝ}
    (hd : d ≠ 0) (hb : -1 < b) (hr : Tendsto r l (𝓝 d)) (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ tailFactor (r t) (u t) (w t) (q t)) l
      (𝓝 ((side a d ^ 2 / d^2)^((b+1)/2))) := by
  let s (t : ι) := side (w t) (r t*u t)
  have hs : Tendsto s l (𝓝 (side a d)) := by
    rcases lt_or_gt_of_ne hd with h | h
    · rw [show side a d = a from ite_eq_left h]
      apply hw.congr'
      filter_upwards [hr.eventually (gt_mem_nhds h), hu.eventually_gt_atTop 0] with t ht ht'
      simp [s,side,mul_neg_of_neg_of_pos ht ht']
    · rw [show side a d = 1-a from ite_eq_right h.not_gt]
      have ht := (tendsto_const_nhds (x := (1 : ℝ))).sub hw
      apply ht.congr'
      filter_upwards [hr.eventually (lt_mem_nhds h), hu.eventually_gt_atTop 0] with t ht ht'
      simp [s,side,(mul_pos ht ht').not_gt]
  have hquot : Tendsto (fun t ↦ s t / u t) l (𝓝 0) := by
    simpa only [div_eq_mul_inv, mul_zero, Function.comp_apply] using hs.mul (tendsto_inv_atTop_zero.comp hu)
  have hden : Tendsto (fun t ↦ (r t)^2+(s t/u t)^2) l (𝓝 (d^2)) := by
    simpa only [zero_pow (by decide : (2 : ℕ) ≠ 0), add_zero] using (hr.pow 2).add (hquot.pow 2)
  have hb' : 0 < (b+1)/2 := by linarith
  exact ((hs.pow 2).div hden (pow_ne_zero 2 hd)).rpow
    ((hq.add_const 1).div_const 2) (Or.inr hb')


def meanOffset (q w : ℝ) : ℝ := halfMoment q * (1-2*w)

def meanTie (q w : ℝ) : ℝ :=
  exp (-((q+1)/2) * log (1+(meanOffset q w / max w (1-w))^2))

def heldMeanHeight (x : Fin n → ℝ) (μ q w : ℝ) : ℝ :=
  exp (n * logPeak q) * ∏ i, if x i = μ then meanTie q w
    else (side w (x i-μ)^2/(x i-μ)^2)^((q+1)/2)

def heldMeanJoin (μ q u w : ℝ) : ℝ := μ - meanOffset q w / u

private theorem logPeak_continuousAt {q : ℝ} (hq : 0 < q) : ContinuousAt logPeak q := by
  have hΓ {a : ℝ} (ha : 0 < a) : ContinuousAt Gamma a :=
    (differentiableAt_Gamma fun k ↦ by
      have hk : 0 ≤ (k : ℝ) := by positivity
      linarith).continuousAt
  have hg₁ : ContinuousAt (fun t : ℝ ↦ Gamma ((t+1)/2)) q :=
    (hΓ (by positivity : 0 < (q+1)/2)).comp (f := fun t : ℝ ↦ (t+1)/2) (by fun_prop)
  have hg₂ : ContinuousAt (fun t : ℝ ↦ Gamma (t/2)) q :=
    (hΓ (by positivity : 0 < q/2)).comp (f := fun t : ℝ ↦ t/2) (by fun_prop)
  have hlog : ContinuousAt (fun t : ℝ ↦ log (t*π)) q :=
    (continuousAt_id.mul continuousAt_const).log (mul_pos hq pi_pos).ne'
  unfold logPeak TDist.logNormalizer
  exact (continuousAt_const.add
    (((hg₁.log (Gamma_pos_of_pos (by positivity)).ne').sub
      (hg₂.log (Gamma_pos_of_pos (by positivity)).ne')).sub (hlog.div_const 2))).add
        ((continuousAt_log hq.ne').div_const 2)

private theorem halfMoment_pos {q : ℝ} (hq : 1 < q) : 0 < halfMoment q := by
  unfold halfMoment
  exact div_pos (Gamma_pos_of_pos (by linarith))
    (mul_pos (sqrt_pos.2 pi_pos) (Gamma_pos_of_pos (by linarith)))

private theorem max_nonzero (w : ℝ) : max w (1-w) ≠ 0 := by
  have h₀ := le_max_left w (1-w)
  have h₁ := le_max_right w (1-w)
  intro h
  rw [h] at h₀ h₁
  linarith

private theorem meanTie_eq {q w : ℝ} (hq : 1 < q) :
    tieFactor (meanOffset q w) w q = meanTie q w := by
  have hm := halfMoment_pos hq
  unfold meanTie tieFactor loss side
  by_cases hw : (1 : ℝ)/2 < w
  · have h : meanOffset q w < 0 := mul_neg_of_pos_of_neg hm (by linarith)
    simp [h, max_eq_left (show 1-w ≤ w by linarith)]
  · have h : 0 ≤ meanOffset q w := mul_nonneg hm.le (by linarith)
    simp [h.not_gt, max_eq_right (show w ≤ 1-w by linarith)]

theorem halfMoment_continuousAt {q : ℝ} (hq : 1 < q) : ContinuousAt halfMoment q := by
  have hΓ {a : ℝ} (ha : 0 < a) : ContinuousAt Gamma a :=
    (differentiableAt_Gamma fun k ↦ by
      have hk : 0 ≤ (k : ℝ) := by positivity
      linarith).continuousAt
  have hg₁ : ContinuousAt (fun t : ℝ ↦ Gamma ((t-1)/2)) q :=
    (hΓ (by linarith : 0 < (q-1)/2)).comp (f := fun t : ℝ ↦ (t-1)/2) (by fun_prop)
  have hg₂ : ContinuousAt (fun t : ℝ ↦ Gamma (t/2)) q :=
    (hΓ (by linarith : 0 < q/2)).comp (f := fun t : ℝ ↦ t/2) (by fun_prop)
  exact hg₁.div (hg₂.const_mul _) (mul_pos (sqrt_pos.2 pi_pos)
    (Gamma_pos_of_pos (by linarith))).ne'

/-- The normalized held-mean product has a joint finite limit at every
limiting skew and finite shape above one, including the shape-two
endpoint. The tied factor uses the broad side. -/
theorem heldMean_remnant_limit_moving {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {b a : ℝ} (hb : 1 < b) {u w q : ι → ℝ} (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) (hq : Tendsto q l (𝓝 b)) :
    Tendsto (fun t ↦ remnant x μ (q t) (w t) (heldMeanJoin μ (q t) (u t) (w t)) (u t)) l
      (𝓝 (heldMeanHeight x μ b a)) := by
  let c (t : ι) := heldMeanJoin μ (q t) (u t) (w t)
  have hM : Tendsto (fun t ↦ meanOffset (q t) (w t)) l (𝓝 (meanOffset b a)) :=
    ((halfMoment_continuousAt hb).tendsto.comp hq).mul ((hw.const_mul 2).const_sub 1)
  have hC : Tendsto c l (𝓝 μ) := by
    simpa only [c, heldMeanJoin, div_eq_mul_inv, Function.comp_apply, mul_zero, sub_zero] using
      (tendsto_const_nhds (x := μ)).sub (hM.mul (tendsto_inv_atTop_zero.comp hu))
  have hPeak := continuous_exp.continuousAt.tendsto.comp
    (((logPeak_continuousAt (by linarith : 0 < b)).tendsto.comp hq).const_mul (n : ℝ))
  unfold remnant heldMeanHeight
  apply hPeak.mul
  apply tendsto_finsetProd
  intro i _
  by_cases hi : x i = μ
  · simp only [hi, ite_true]
    have hmax : Tendsto (fun t ↦ max (w t) (1-w t)) l (𝓝 (max a (1-a))) :=
      hw.max (hw.const_sub 1)
    have hr := hM.div hmax (max_nonzero a)
    have hl := (continuousAt_log (show 1+(meanOffset b a/max a (1-a))^2 ≠ 0 by positivity)).tendsto.comp
      ((hr.pow 2).const_add 1)
    have hq' := ((hq.add_const 1).div_const 2).neg
    have ht := continuous_exp.continuousAt.tendsto.comp (hq'.mul hl)
    apply ht.congr'
    filter_upwards [hu.eventually_gt_atTop 0,hq.eventually (lt_mem_nhds hb)] with t ht ht'
    change meanTie (q t) (w t) =
      tieFactor ((μ-heldMeanJoin μ (q t) (u t) (w t))*u t) (w t) (q t)
    rw [← meanTie_eq ht']
    congr 1
    unfold heldMeanJoin
    field_simp
    ring
  · simp only [hi, ite_false]
    exact tailFactor_limit (sub_ne_zero.mpr hi) (by linarith)
      ((tendsto_const_nhds (x := x i)).sub hC) hu hw hq

/-- The fixed-shape specialization retains all limiting skew values. -/
theorem heldMean_remnant_limit {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q a : ℝ} (hq : 2 < q) {u w : ι → ℝ} (hu : Tendsto u l atTop)
    (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ remnant x μ q (w t) (heldMeanJoin μ q (u t) (w t)) (u t)) l
      (𝓝 (heldMeanHeight x μ q a)) :=
  heldMean_remnant_limit_moving x μ (by linarith) hu hw (q := fun _ ↦ q) tendsto_const_nhds

def freeMeanHeight (x : Fin n → ℝ) (y q w : ℝ) : ℝ :=
  exp (n * logPeak q) * ∏ i, if x i = y then 1
    else (side w (x i-y)^2/(x i-y)^2)^((q+1)/2)

private def majorant (x : Fin n → ℝ) (y q w c u : ℝ) : ℝ :=
  exp (n * logPeak q) * ∏ i, if x i = y then 1 else tailFactor (x i-c) u w q

/-- Dropping the tied penalties gives the sharp normalized upper envelope
for a free join. The majorant converges at every finite limiting shape,
including shape two and all skew endpoints, and equality holds on the
exact-join path. -/
theorem freeMean_remnant_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {c u w q : ι → ℝ} {a b : ℝ} (hb : 0 < b)
    (hc : Tendsto c l (𝓝 y)) (hu : Tendsto u l atTop) (hw : Tendsto w l (𝓝 a))
    (hq : Tendsto q l (𝓝 b)) :
    ∃ g : ι → ℝ, Tendsto g l (𝓝 (freeMeanHeight x y b a)) ∧
      ∀ᶠ t in l, remnant x y (q t) (w t) (c t) (u t) ≤ g t ∧
        (c t = y → remnant x y (q t) (w t) (c t) (u t) = g t) := by
  refine ⟨fun t ↦ majorant x y (q t) (w t) (c t) (u t), ?_, ?_⟩
  · unfold majorant freeMeanHeight
    have hpeak := continuous_exp.continuousAt.tendsto.comp
      (((logPeak_continuousAt hb).tendsto.comp hq).const_mul (n : ℝ))
    apply hpeak.mul
    apply tendsto_finsetProd
    intro i _
    by_cases hi : x i = y
    · simp only [hi, ite_true]
      exact tendsto_const_nhds
    · simp only [hi, ite_false]
      exact tailFactor_limit (sub_ne_zero.mpr hi) (by linarith)
        ((tendsto_const_nhds (x := x i)).sub hc) hu hw hq
  · filter_upwards [hq.eventually (lt_mem_nhds hb)] with t ht
    constructor
    · unfold remnant majorant
      apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
      apply Finset.prod_le_prod₀
      · intro i _
        split
        · exact exp_nonneg _
        · unfold tailFactor
          exact rpow_nonneg (by positivity) _
      · intro i _
        split
        · unfold tieFactor
          apply exp_le_one_iff.mpr
          exact mul_nonpos_of_nonpos_of_nonneg (by linarith)
            (log_nonneg (le_add_of_nonneg_right (sq_nonneg _)))
        · exact le_rfl
    · intro he
      unfold remnant majorant
      congr 1
      apply Finset.prod_congr rfl
      intro i _
      by_cases hi : x i = y
      · simp [hi, he,tieFactor,loss]
      · simp [hi]

end
end UnivariateML.SS3Collapse

end
