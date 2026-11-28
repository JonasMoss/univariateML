module

public import UnivariateML.Family.SS3HeldSkew
public import UnivariateML.Family.SS3HeldShapeSd
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Joint half faces with shape moving to a finite value or infinity -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3VariableHalf

open TwoPieceStudent SS3HeldShapeSkew SS3HeldSkew SS3Normal

noncomputable section

variable {n : ℕ}

def broad (x : Fin n → ℝ) (c s q : ℝ) : ℝ :=
  exp (n*log 2)*TDist.likelihood x c q s

def broadNormal (x : Fin n → ℝ) (c s : ℝ) : ℝ :=
  exp (n*log 2) * ∏ i, TDist.normalDensity c s (x i)

private theorem ordinaryKernel {r s q v : ℝ} (hs : 0 < s) (hq : 0 < q) (hv : 0 < v) :
    ((r * denominatorInverse s q) / v)^2 = r^2/(q*(s*v)^2) := by
  unfold denominatorInverse
  rw [div_pow,mul_pow,one_div,inv_pow,mul_pow,sq_sqrt hq.le,mul_pow]
  field_simp [hs.ne',hq.ne',hv.ne']

private theorem ordinaryPeak {q s : ℝ} (hq : 0 < q) (hs : 0 < s) :
    logPeak q + log (denominatorInverse s q) = log 2 + TDist.logNormalizer q - log s := by
  unfold logPeak denominatorInverse
  rw [log_div one_ne_zero (mul_ne_zero (sqrt_pos.2 hq).ne' hs.ne'),log_one,zero_sub,
    log_mul (sqrt_pos.2 hq).ne' hs.ne',log_sqrt hq.le]
  ring

private theorem side_pos {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (r : ℝ) : 0 < side w r := by
  unfold side
  split
  · exact hw.1
  · exact sub_pos.mpr hw.2

/-- Each observation's density is its side fraction times twice the
symmetric Student density at its own side width. The total width
normalizer is the same on both sides. -/
theorem density_product (x : Fin n → ℝ) {c s q w : ℝ}
    (hs : 0 < s) (hq : 0 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    objective x w (c,s,q) =
      ∏ i, let v := side w ((x i-c)*denominatorInverse s q)
           2*v*TDist.density c q (s*v) (x i) := by
  let v (i : Fin n) := side w ((x i-c)*denominatorInverse s q)
  have h (i : Fin n) : 2*v i*TDist.density c q (s*v i) (x i) =
      exp (logPeak q + log (denominatorInverse s q) -
        (q+1)/2*loss w ((x i-c)*denominatorInverse s q)) := by
    have hv := side_pos hw ((x i-c)*denominatorInverse s q)
    unfold TDist.density loss
    rw [ordinaryPeak hq hs, ordinaryKernel hs hq hv, ← exp_log (mul_pos two_pos hv),
      ← exp_add,log_mul two_ne_zero hv.ne',log_mul hs.ne' hv.ne']
    congr 1
    ring
  unfold SS3HeldSkew.objective value logLik
  rw [show (∏ i, (let v := side w ((x i-c)*denominatorInverse s q)
       2*v*TDist.density c q (s*v) (x i))) = ∏ i, 2*v i*TDist.density c q (s*v i) (x i) from rfl]
  simp_rw [h]
  rw [← exp_sum]
  congr 1
  simp only [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]

private theorem broad_eq (x : Fin n → ℝ) (c s q : ℝ) (_hs : 0 < s) (_hq : 0 < q) :
    broad x c s q = ∏ i, 2*TDist.density c q s (x i) := by
  rw [broad,exp_nat_mul,exp_log (by norm_num : 0 < (2 : ℝ)),
    TDist.likelihood,TDist.logLik,exp_sum]
  rw [Finset.prod_mul_distrib]
  simp [TDist.density]

private theorem broad_upper (x : Fin n → ℝ) {c q s w : ℝ}
    (hq : 0 < q) (hs : 0 < s) (hw : w ∈ Ioo (0 : ℝ) 1) (hW : w ≤ 1-w) :
    objective x w (c,s,q) ≤ exp (n*log (1-w))*broad x c (s*(1-w)) q := by
  let W := 1-w
  have hW' : 0 < W := sub_pos.mpr hw.2
  rw [broad,TDist.likelihood,← exp_add,← exp_add]
  apply exp_le_exp.mpr
  change logLik x q w (c,denominatorInverse s q) ≤ _
  unfold logLik TDist.logLik
  rw [ordinaryPeak hq hs]
  simp only [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  rw [log_mul hs.ne' hW'.ne']
  have ht (i : Fin n) :
      log (1+(x i-c)^2/(q*(s*W)^2)) ≤ loss w ((x i-c)*denominatorInverse s q) := by
    let r := (x i-c)*denominatorInverse s q
    let v := side w r
    have hv : 0 < v := side_pos hw r
    have hle : v ≤ W := by
      unfold v side W
      split
      · exact hW
      · exact le_rfl
    unfold loss
    rw [ordinaryKernel hs hq hv]
    apply log_le_log (by positivity)
    apply add_le_add_right
    exact div_le_div_of_nonneg_left (sq_nonneg _) (by positivity)
      (mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ (mul_nonneg hs.le hv.le) (mul_le_mul_of_nonneg_left hle hs.le) 2) hq.le)
  have hsum := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ ht i)
  have h := mul_le_mul_of_nonneg_left hsum (by linarith : 0 ≤ (q+1)/2)
  nlinarith only [h]

private theorem broad_supported_eq (x : Fin n → ℝ) {c q s w : ℝ}
    (hq : 0 < q) (hs : 0 < s) (hw : w ∈ Ioo (0 : ℝ) 1) (hc : ∀ i, c ≤ x i) :
    objective x w (c,s,q) = exp (n*log (1-w))*broad x c (s*(1-w)) q := by
  rw [density_product x hs hq hw,broad_eq x c (s*(1-w)) q (mul_pos hs (sub_pos.mpr hw.2)) hq]
  have hu : 0 < denominatorInverse s q := by unfold denominatorInverse; positivity
  simp_rw [show ∀ i, side w ((x i-c)*denominatorInverse s q) = 1-w from
    fun i ↦ ite_eq_right (not_lt_of_ge (mul_nonneg (sub_nonneg.mpr (hc i)) hu.le))]
  rw [exp_nat_mul,exp_log (sub_pos.mpr hw.2)]
  simp_rw [show ∀ d : ℝ, 2*(1-w)*d = (1-w)*(2*d) by intro; ring]
  rw [Finset.prod_mul_distrib]
  simp

/-- The broad half profiles at positive width converge jointly to
their finite-shape or normal counterparts. -/
theorem broad_profiles {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {c s q : ι → ℝ}
    {y a : ℝ} (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a)) :
    (∀ b > 0, Tendsto q l (𝓝 b) →
      Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l (𝓝 (broad x y a b))) ∧
    (Tendsto q l atTop → Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l
      (𝓝 (broadNormal x y a))) := by
  constructor
  · intro b hb hq
    have hEq {c s q : ℝ} (hs : 0 < s) (hq : 0 < q) :
        broad x c s q = exp (n*log 2) * objective x (1/2) (c,2*s,q) := by
      rw [broad,density_product x (mul_pos two_pos hs) hq
        (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)]
      have he (r : ℝ) : side (1/2 : ℝ) r = 1/2 := by unfold side; split <;> norm_num
      simp only [he]
      have hh : 2*s*(1/2) = s := by ring
      rw [hh]
      congr 1
      rw [TDist.likelihood,TDist.logLik,exp_sum]
      norm_num [TDist.density]
    have hu : Tendsto (fun t ↦ denominatorInverse (2*s t) (q t)) l
        (𝓝 (denominatorInverse (2*a) b)) :=
      (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul (hs.const_mul 2))
        (mul_pos (sqrt_pos.2 hb) (mul_pos two_pos ha)).ne'
    have hp : 0 < denominatorInverse (2*a) b := by unfold denominatorInverse; positivity
    have ht := SS3VariableShape.finite_shape_face x hb hp
      (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num) hq hc hu tendsto_const_nhds
    rw [hEq ha hb]
    apply (ht.const_mul (exp (n*log 2))).congr'
    filter_upwards [hs.eventually (lt_mem_nhds ha),hq.eventually (lt_mem_nhds hb)] with t hs hq
    rw [hEq hs hq]
    rfl
  · intro hq
    exact (Student2Normal.moving_normal_face x ha hc hs hq).const_mul _


/-- For a positive limiting ordinary width, the full-height broad
profile bounds moving joins at the right endpoint. An exact supporting
join attains that value, and any strictly unsupported datum kills the product. -/
theorem right_half_envelope {ι : Type*} {l : Filter ι}
    (x : Fin n → ℝ) {c s q w : ι → ℝ} {y a B : ℝ}
    (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a))
    (hq : ∀ᶠ t in l, 2 < q t) (hw : Tendsto w l (𝓝[Ioo 0 1] 0))
    (hB : Tendsto (fun t ↦ broad x (c t) (s t*(1-w t)) (q t)) l (𝓝 B)) :
    (∀ M > B, ∀ᶠ t in l, objective x (w t) (c t,s t,q t) < M) ∧
    ((∀ᶠ t in l, ∀ i, c t ≤ x i) → Tendsto (fun t ↦ objective x (w t) (c t,s t,q t)) l (𝓝 B)) ∧
    ((∃ i, x i < y) → Tendsto (fun t ↦ objective x (w t) (c t,s t,q t)) l (𝓝 0)) := by
  obtain ⟨hw₀,hw'⟩ := tendsto_nhdsWithin_iff.mp hw
  have hW : Tendsto (fun t ↦ 1-w t) l (𝓝 1) := by
    simpa only [sub_zero] using hw₀.const_sub 1
  have hP := continuous_exp.continuousAt.tendsto.comp ((hW.log one_ne_zero).const_mul (n : ℝ))
  simp only [log_one,mul_zero,exp_zero] at hP
  have hlim := hP.mul hB
  rw [one_mul] at hlim
  refine ⟨?_,?_,?_⟩
  · intro M hM
    filter_upwards [hq,hw',hs.eventually (lt_mem_nhds ha),
        hw₀.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/2)),
        hlim.eventually (gt_mem_nhds hM)] with t hq hw hs hW hlt
    exact (broad_upper x (by linarith) hs hw (by linarith)).trans_lt hlt
  · intro hsup
    apply hlim.congr'
    filter_upwards [hq,hw',hs.eventually (lt_mem_nhds ha),hsup] with t hq hw hs hsup
    exact (broad_supported_eq x (by linarith) hs hw hsup).symm
  · rintro ⟨i,hi⟩
    let bound (j : Fin n) (t : ι) :=
      if j = i then 4*s t*(w t)^2 / ((s t*w t)^2+(x i-c t)^2) else 4/s t
    let E (j : Fin n) : ℝ := if j = i then 0 else 4/a
    have hnum (j : Fin n) : Tendsto (bound j) l (𝓝 (E j)) := by
      by_cases he : j = i
      · simp only [bound,E,he,ite_true]
        have h₁ := ((hs.const_mul 4).mul (hw₀.pow 2))
        have h₂ := ((hs.mul hw₀).pow 2).add (((tendsto_const_nhds (x := x i)).sub hc).pow 2)
        have hr := h₁.div h₂ (by simpa using (sq_pos_of_ne_zero (sub_neg.mpr hi).ne).ne')
        change Tendsto ((fun t ↦ 4*s t*(w t)^2) / (fun t ↦ (s t*w t)^2+(x i-c t)^2)) l (𝓝 0)
        simpa only [mul_zero,zero_pow (by decide : (2 : ℕ) ≠ 0),zero_add,zero_div] using hr
      · simp only [bound,E,he,ite_false]
        exact (tendsto_const_nhds (x := (4 : ℝ))).div hs ha.ne'
    have hprod := tendsto_finsetProd Finset.univ fun j _ ↦ hnum j
    rw [show (∏ j, E j) = 0 from Finset.prod_eq_zero (Finset.mem_univ i) (by simp [E])] at hprod
    refine squeeze_zero' (.of_forall fun _ ↦ exp_nonneg _) ?_ hprod
    filter_upwards [hq,hw',hs.eventually (lt_mem_nhds ha),hc.eventually (lt_mem_nhds hi)] with t hq hw hs ht
    have Hq : 0 < q t := by linarith
    have hu : 0 < denominatorInverse (s t) (q t) := by unfold denominatorInverse; positivity
    rw [density_product x hs Hq hw]
    apply Finset.prod_le_prod₀
    · intro j _
      exact mul_nonneg (mul_nonneg (by norm_num) (side_pos hw _).le) (exp_nonneg _)
    · intro j _
      let v := side (w t) ((x j-c t)*denominatorInverse (s t) (q t))
      have hv : 0 < v := side_pos hw _
      have hh := Student2Normal.student_density_rational_upper (m := c t) (q := q t)
        (s := s t*v) (y := x j) (by linarith) (mul_pos hs hv)
      have h := mul_le_mul_of_nonneg_left hh (show 0 ≤ 2*v by positivity)
      by_cases he : j = i
      · subst j
        have he' : v = w t := ite_eq_left (mul_neg_of_neg_of_pos (sub_neg.mpr ht) hu)
        change 2*v*TDist.density (c t) (q t) (s t*v) (x i) ≤ bound i t
        rw [he'] at h ⊢
        simp only [bound,ite_true]
        convert h using 1
        ring
      · change 2*v*TDist.density (c t) (q t) (s t*v) (x j) ≤ bound j t
        rw [show bound j t = 4/s t by simp [bound,he]]
        refine h.trans ?_
        have hden : 0 < (s t*v)^2+(x j-c t)^2 :=
          add_pos_of_pos_of_nonneg (pow_pos (mul_pos hs hv) 2) (sq_nonneg _)
        apply (le_div_iff₀ hs).mpr
        rw [← mul_div_assoc, div_mul_eq_mul_div]
        apply (div_le_iff₀ hden).mpr
        nlinarith [sq_nonneg (x j-c t)]


def broadAt (x : Fin n → ℝ) (c s : ℝ) : Option ℝ → ℝ
  | some b => broad x c s b
  | none => broadNormal x c s

def shapeLimit {ι : Type*} (q : ι → ℝ) (l : Filter ι) : Option ℝ → Prop
  | some b => 2 ≤ b ∧ Tendsto q l (𝓝 b)
  | none => Tendsto q l atTop

def halfHeight (x : Fin n → ℝ) (hn : 0 < n) (s : ℝ) (b : Option ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  broadAt y (SS3HeldShapeSd.low y hn) s b

theorem broadAt_nonneg (x : Fin n → ℝ) (c s : ℝ) (b : Option ℝ) :
    0 ≤ broadAt x c s b := by
  cases b
  · exact mul_nonneg (exp_nonneg _) (Finset.prod_nonneg fun _ _ ↦ exp_nonneg _)
  · exact mul_nonneg (exp_nonneg _) (exp_nonneg _)

private theorem broadAt_mono (x : Fin n → ℝ) {c y s : ℝ} (hs : 0 < s)
    (hcy : c ≤ y) (hy : ∀ i, y ≤ x i) {b : Option ℝ} (hb : ∀ v, b = some v → 2 ≤ v) :
    broadAt x c s b ≤ broadAt x y s b := by
  have hsq (i : Fin n) : (x i-y)^2 ≤ (x i-c)^2 :=
    pow_le_pow_left₀ (sub_nonneg.mpr (hy i)) (sub_le_sub_left hcy _) 2
  cases b with
  | none =>
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    apply Finset.prod_le_prod₀
    · intro i _
      exact exp_nonneg _
    · intro i _
      unfold TDist.normalDensity
      apply exp_le_exp.mpr
      have h := div_le_div_of_nonneg_right (hsq i) (show 0 ≤ 2*s^2 by positivity)
      rw [mul_comm (2 : ℝ), ← div_div, ← div_div] at h
      linarith
  | some q =>
    have hq : 0 < q := by linarith [hb q rfl]
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    unfold TDist.likelihood
    apply exp_le_exp.mpr
    apply Finset.sum_le_sum
    intro i _
    have he := log_le_log (show 0 < 1+(x i-y)^2/(q*s^2) by positivity)
      (add_le_add_right (div_le_div_of_nonneg_right (hsq i) (by positivity)) 1)
    have hh := mul_le_mul_of_nonneg_left he (show 0 ≤ (q+1)/2 by positivity)
    exact sub_le_sub_left hh _

theorem broadAt_limit {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {c s q : ι → ℝ} {y a : ℝ} {b : Option ℝ} (ha : 0 < a) (hc : Tendsto c l (𝓝 y))
    (hs : Tendsto s l (𝓝 a)) (hq : shapeLimit q l b) :
    Tendsto (fun t ↦ broad x (c t) (s t) (q t)) l (𝓝 (broadAt x y a b)) := by
  cases b with
  | none => exact (broad_profiles x ha hc hs).2 hq
  | some b =>
    have hb : 2 ≤ b := hq.1
    exact (broad_profiles x ha hc hs).1 b (by linarith) hq.2

theorem reflect_filter {ι : Type*} {l : Filter ι} {w : ι → ℝ}
    (hw : Tendsto w l (𝓝[Ioo 0 1] 1)) : Tendsto (fun t ↦ 1-w t) l (𝓝[Ioo 0 1] 0) := by
  obtain ⟨h,h'⟩ := tendsto_nhdsWithin_iff.mp hw
  exact tendsto_nhdsWithin_iff.mpr ⟨by
      simpa only [sub_self] using (tendsto_const_nhds (x := (1 : ℝ))).sub h,
    h'.mono fun _ ht ↦ ⟨sub_pos.mpr ht.2,sub_lt_self _ ht.1⟩⟩

/-- At fixed limiting total width, the supporting sample extremes give
the sharp boundary height, jointly for finite shape and the normal end. -/
theorem extreme_half_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {c s q w : ι → ℝ} {y a : ℝ} {b : Option ℝ}
    (ha : 0 < a) (hc : Tendsto c l (𝓝 y)) (hs : Tendsto s l (𝓝 a))
    (hq : ∀ᶠ t in l, 2 < q t) (hb : shapeLimit q l b) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    (∀ M > halfHeight x hn a b left, ∀ᶠ t in l, objective x (w t) (c t,s t,q t) < M) ∧
    ∃ e : ℝ, (∃ i, x i = e) ∧ Tendsto (fun t ↦ objective x (w t) (e,s t,q t)) l
      (𝓝 (halfHeight x hn a b left)) := by
  have right (d : Fin n → ℝ) {c w : ι → ℝ} {y : ℝ} (hc : Tendsto c l (𝓝 y))
      (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
      (∀ M > halfHeight d hn a b false, ∀ᶠ t in l, objective d (w t) (c t,s t,q t) < M) ∧
      Tendsto (fun t ↦ objective d (w t) (SS3HeldShapeSd.low d hn,s t,q t)) l
        (𝓝 (halfHeight d hn a b false)) := by
    let e := SS3HeldShapeSd.low d hn
    have hmin (i : Fin n) : e ≤ d i :=
      Finset.min'_le _ _ (Finset.mem_image_of_mem d (Finset.mem_univ i))
    have he : ∃ i, d i = e := by
      have h := Finset.min'_mem (Finset.univ.image d)
        ⟨d ⟨0,hn⟩, Finset.mem_image_of_mem d (Finset.mem_univ _)⟩
      obtain ⟨i,_,hi⟩ := Finset.mem_image.mp h
      exact ⟨i,hi⟩
    have hW : Tendsto (fun t ↦ s t*(1-w t)) l (𝓝 a) := by
      have h := hs.mul ((tendsto_nhdsWithin_iff.mp hw).1.const_sub 1)
      rwa [sub_zero,mul_one] at h
    have hB := broadAt_limit d ha hc hW hb
    have h := right_half_envelope d ha hc hs hq hw hB
    constructor
    · intro M hM
      by_cases hsup : ∀ i, y ≤ d i
      · obtain ⟨i,hi⟩ := he
        have hy : y ≤ e := hi ▸ hsup i
        have hle := broadAt_mono d ha hy hmin (b := b) (by
          intro v hv
          subst b
          exact hb.1)
        exact h.1 M (hle.trans_lt hM)
      · push Not at hsup
        exact (h.2.2 hsup).eventually (gt_mem_nhds ((broadAt_nonneg d e a b).trans_lt hM))
    · have he : Tendsto (fun _ : ι ↦ e) l (𝓝 e) := tendsto_const_nhds
      have hh := right_half_envelope d ha he hs hq hw (broadAt_limit d ha he hW hb)
      exact hh.2.1 (.of_forall fun _ ↦ hmin)
  have hlow (d : Fin n → ℝ) : ∃ i, d i = SS3HeldShapeSd.low d hn := by
    have h := Finset.min'_mem (Finset.univ.image d)
      ⟨d ⟨0,hn⟩, Finset.mem_image_of_mem d (Finset.mem_univ _)⟩
    obtain ⟨i,_,hi⟩ := Finset.mem_image.mp h
    exact ⟨i,hi⟩
  cases left
  · exact ⟨(right x hc hw).1,_,hlow x,(right x hc hw).2⟩
  · let d := fun i ↦ -x i
    let e := SS3HeldShapeSd.low d hn
    have h := right d hc.neg (reflect_filter hw)
    refine ⟨?_, -e, ?_, ?_⟩
    · intro M hM
      exact (h.1 M hM).mono fun t ht ↦ by
        unfold objective at ht ⊢
        rwa [SS3HeldShapeSd.value_reflect] at ht
    · obtain ⟨i,hi⟩ := hlow d
      exact ⟨i, by have h' : -x i = e := hi; linarith⟩
    · exact h.2.congr fun t ↦ by
        simpa only [objective,neg_neg] using
          SS3HeldShapeSd.value_reflect x (q t) (w t) (-e) (denominatorInverse (s t) (q t))

end
end UnivariateML.SS3VariableHalf

end
