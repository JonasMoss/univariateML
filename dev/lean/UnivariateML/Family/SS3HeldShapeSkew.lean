module

public import UnivariateML.Family.TwoPieceStudent
public import UnivariateML.Generic.Compactification
public import UnivariateML.Generic.Escape
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Joint location and width at held Student shape and skew -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldShapeSkew

open TwoPieceStudent

noncomputable section

variable {n : ℕ}

def loss (w r : ℝ) : ℝ := log (1 + (r / side w r)^2)

def logLik (x : Fin n → ℝ) (q w : ℝ) (p : ℝ × ℝ) : ℝ :=
  n * (logPeak q + log p.2) - (q+1)/2 * ∑ i, loss w ((x i-p.1)*p.2)

private theorem side_bounds {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (r : ℝ) :
    0 < side w r ∧ side w r ≤ 1 := by
  unfold side
  split <;> constructor <;> linarith [hw.1, hw.2]

private theorem loss_nonneg (w r : ℝ) : 0 ≤ loss w r :=
  log_nonneg (le_add_of_nonneg_right (sq_nonneg _))

private theorem loss_ge {w r : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (hr : r ≠ 0) :
    2 * log |r / side w r| ≤ loss w r := by
  have hs := (side_bounds hw r).1
  have h := log_le_log (sq_pos_of_ne_zero (div_ne_zero hr hs.ne'))
    (le_add_of_nonneg_left zero_le_one)
  rwa [log_pow, ← log_abs (r / side w r), Nat.cast_ofNat] at h

private theorem off_count (x : Fin n → ℝ) (y q : ℝ) :
    (n : ℝ) + TDist.exponent x y q =
      (q+1) * ((Finset.univ.filter (fun i ↦ x i ≠ y)).card : ℝ) := by
  have h : TDist.multiplicity x y + (Finset.univ.filter (fun i ↦ x i ≠ y)).card = n := by
    unfold TDist.multiplicity
    rw [Finset.card_filter_add_card_filter_not, Finset.card_univ, Fintype.card_fin]
  have h' : (TDist.multiplicity x y : ℝ) +
      ((Finset.univ.filter (fun i ↦ x i ≠ y)).card : ℝ) = n := by exact_mod_cast h
  unfold TDist.exponent
  nlinarith only [h', congrArg (q * ·) h']

/-- The upper bound after extracting the exact width exponent has the sharp
finite limit at a moving join. At the exact join its value is realized
asymptotically. -/
theorem collapse_envelope {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y q w : ℝ)
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) {c u : ι → ℝ}
    (hc : Tendsto c l (𝓝 y)) (hu : Tendsto u l atTop) :
    ∃ g : ι → ℝ, Tendsto g l (𝓝 (collapseLogHeight x y q w 0)) ∧
      ∀ᶠ t in l, logLik x q w (c t, u t) ≤ -TDist.exponent x y q * log (u t) + g t := by
  classical
  let off := Finset.univ.filter (fun i ↦ x i ≠ y)
  let s (i : Fin n) := side w (x i-y)
  let f (i : Fin n) (a : ℝ) := 2 * log |(x i-a) / s i|
  let g (t : ι) := n * logPeak q - (q+1)/2 * ∑ i ∈ off, f i (c t)
  refine ⟨g, ?_, ?_⟩
  · have hf (i) (hi : i ∈ off) : ContinuousAt (f i) y := by
      have hd : x i ≠ y := (Finset.mem_filter.mp hi).2
      have hs := (side_bounds hw (x i-y)).1
      apply ContinuousAt.const_mul
      exact (((continuousAt_const.sub continuousAt_id).div_const _).abs.log
        (abs_ne_zero.mpr (div_ne_zero (sub_ne_zero.mpr hd) hs.ne')))
    have hsum : ContinuousAt (fun a ↦ ∑ i ∈ off, f i a) y :=
      by
        generalize off = a at hf ⊢
        induction a using Finset.induction_on with
        | empty => simpa using (continuousAt_const (x := y) (y := (0 : ℝ)))
        | insert i a hi ih =>
          simp only [Finset.sum_insert hi]
          exact (hf i (Finset.mem_insert_self _ _)).add
            (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))
    have he : collapseLogHeight x y q w 0 =
        n * logPeak q - (q+1)/2 * ∑ i ∈ off, f i y := by
      unfold collapseLogHeight
      congr 2
      rw [Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : x i = y <;> simp [hi, f, s, log_pow, log_abs]
    rw [he]
    exact (continuousAt_const.sub (hsum.const_mul _)).tendsto.comp hc
  · have hsign : ∀ᶠ t in l, ∀ i ∈ off,
        (x i-c t < 0 ↔ x i-y < 0) ∧ x i-c t ≠ 0 := by
      rw [eventually_all_finset]
      intro i hi
      rcases lt_or_gt_of_ne (Finset.mem_filter.mp hi).2 with h | h
      · filter_upwards [hc.eventually (lt_mem_nhds h)] with t ht
        exact ⟨⟨fun _ ↦ sub_neg.mpr h, fun _ ↦ sub_neg.mpr ht⟩, (sub_neg.mpr ht).ne⟩
      · filter_upwards [hc.eventually (gt_mem_nhds h)] with t ht
        exact ⟨by simp [sub_neg, h.not_gt, ht.not_gt], (sub_pos.mpr ht).ne'⟩
    filter_upwards [hu.eventually (eventually_gt_atTop (0 : ℝ)), hsign] with t ht hs
    have hterm (i) (hi : i ∈ off) :
        2 * log (u t) + f i (c t) ≤ loss w ((x i-c t)*u t) := by
      have he : side w ((x i-c t)*u t) = s i := by
        dsimp only [s, side]
        simp only [show (x i-c t)*u t < 0 ↔ x i-c t < 0 by rw [mul_neg_iff]; simp [ht, ht.not_gt], (hs i hi).1]
      have he' := loss_ge hw (mul_ne_zero (hs i hi).2 ht.ne')
      rw [he, show (x i-c t)*u t/s i = ((x i-c t)/s i)*u t by ring,
        abs_mul, abs_of_pos ht,
        log_mul (abs_ne_zero.mpr (div_ne_zero (hs i hi).2
          (side_bounds hw (x i-y)).1.ne')) ht.ne'] at he'
      unfold f
      linarith
    have hsum := (Finset.sum_le_sum hterm).trans
      (Finset.sum_le_sum_of_subset_of_nonneg (Finset.filter_subset _ _)
        (fun i _ _ ↦ loss_nonneg w ((x i-c t)*u t)))
    rw [Finset.sum_add_distrib, Finset.sum_const, nsmul_eq_mul] at hsum
    have hb := mul_le_mul_of_nonneg_left hsum (show 0 ≤ (q+1)/2 by linarith)
    have hcount := congrArg (fun a : ℝ ↦ a * log (u t)) (off_count x y q)
    change n * (logPeak q + log (u t)) - (q+1)/2 * ∑ i, loss w ((x i-c t)*u t) ≤ _
    dsimp [g]
    nlinarith only [hb, hcount]


def domain : Set (ℝ × ℝ) := univ ×ˢ Ioi 0

def value (x : Fin n → ℝ) (q w : ℝ) (p : ℝ × ℝ) : ℝ := exp (logLik x q w p)

private theorem loss_eq (w r : ℝ) :
    loss w r = log (1 + (min r 0 / w)^2 + (max r 0 / (1-w))^2) := by
  by_cases h : r < 0
  · simp [loss, side, h, min_eq_left h.le, max_eq_right h.le]
  · simp [loss, side, h, min_eq_right (le_of_not_gt h), max_eq_left (le_of_not_gt h)]

private theorem continuous_loss (w : ℝ) : Continuous (loss w) := by
  rw [show loss w = fun r ↦ log (1 + (min r 0 / w)^2 + (max r 0 / (1-w))^2) from
    funext (loss_eq w)]
  apply Continuous.log (by fun_prop)
  intro r
  positivity

private theorem logLik_continuousOn (x : Fin n → ℝ) (q w : ℝ) :
    ContinuousOn (logLik x q w) domain := by
  unfold logLik
  have hlog : ContinuousOn (fun p : ℝ × ℝ ↦ log p.2) domain :=
    continuous_snd.continuousOn.log (fun p hp ↦ (show 0 < p.2 from hp.2).ne')
  refine ((continuousOn_const.add hlog).const_mul _).sub ?_
  apply ContinuousOn.const_mul
  apply continuousOn_finsetSum
  intro i _
  exact ((continuous_loss w).comp (by fun_prop)).continuousOn

private theorem peak_bound (x : Fin n → ℝ) {q w : ℝ} (hq : 2 < q) (c u : ℝ) :
    logLik x q w (c,u) ≤ n * (logPeak q + log u) := by
  apply sub_le_self
  exact mul_nonneg (by linarith) (Finset.sum_nonneg fun i _ ↦ loss_nonneg w _)

/-- Infinite width and joins escaping to either infinity have zero product
likelihood, uniformly over simultaneous escapes of the other coordinate. -/
theorem remote_ends {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {q : ℝ} (hq : 2 < q) {w c u : ι → ℝ}
    (hw : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1)
    (hu : ∀ᶠ t in l, 0 < u t)
    (he : Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) :
    Tendsto (fun t ↦ value x q (w t) (c t,u t)) l (𝓝 0) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hsmall {a : ℝ} (ha : 0 < a) {t : ι} (ht : 0 < u t) (hle : u t ≤ a) :
      logLik x q (w t) (c t,u t) ≤ n * (logPeak q + log a) :=
    (peak_bound x hq _ _).trans
      (mul_le_mul_of_nonneg_left (add_le_add_right (log_le_log ht hle) _) hn'.le)
  have hpeak : Tendsto (fun a : ℝ ↦ n * (logPeak q + log a)) (𝓝[>] 0) atBot :=
    (tendsto_atBot_add_const_left _ (logPeak q) tendsto_log_nhdsGT_zero).const_mul_atBot hn'
  apply tendsto_exp_atBot.comp
  refine tendsto_atBot.2 fun B ↦ ?_
  have hpos : ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a := self_mem_nhdsWithin
  obtain ⟨a,ha,haB⟩ := (hpos.and
    (hpeak.eventually_le_atBot B)).exists
  rcases he with hzero | hc
  · filter_upwards [hu, hzero.eventually (gt_mem_nhds ha)] with t ht ht'
    exact (hsmall ha ht ht'.le).trans haB
  · let R := exp (|(logPeak q - q * log a - B / n) / (q+1)| + 1)
    have hR : 1 ≤ R := one_le_exp (by positivity)
    have hR' : logPeak q - q * log a - (q+1)*log R ≤ B/n := by
      dsimp [R]
      rw [log_exp]
      have hab := le_abs_self ((logPeak q - q * log a - B / n) / (q+1))
      have hh := (div_le_iff₀ (show 0 < q+1 by linarith)).mp hab
      linarith
    have hsep (i : Fin n) : ∀ᶠ t in l, R ≤ |x i-c t| := by
      filter_upwards [hc.eventually_ge_atTop (R + |x i|)] with t ht
      have h := abs_sub_abs_le_abs_sub (c t) (x i)
      rw [abs_sub_comm] at h
      linarith
    filter_upwards [hw, hu, eventually_all.2 hsep] with t hwt ht hs
    by_cases h : u t ≤ a
    · exact (hsmall ha ht h).trans haB
    · have hterm (i : Fin n) : 2 * log (u t) + 2 * log R ≤ loss (w t) ((x i-c t)*u t) := by
        have hab : 0 < |x i-c t| := lt_of_lt_of_le (by linarith) (hs i)
        have hne : x i-c t ≠ 0 := abs_pos.mp hab
        have hb := side_bounds hwt ((x i-c t)*u t)
        have hdiv : R * u t ≤ |((x i-c t)*u t) / side (w t) ((x i-c t)*u t)| := by
          rw [abs_div, abs_of_pos hb.1, abs_mul, abs_of_pos ht]
          exact (mul_le_mul_of_nonneg_right (hs i) ht.le).trans
            ((le_div_iff₀ hb.1).mpr (mul_le_of_le_one_right (by positivity) hb.2))
        have hl := log_le_log (mul_pos (by linarith) ht) hdiv
        rw [log_mul (by linarith : R ≠ 0) ht.ne'] at hl
        linarith [loss_ge hwt (mul_ne_zero hne ht.ne')]
      have hsum := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hterm i)
      simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hsum
      have hlog := log_le_log ha (le_of_not_ge h)
      have hm := mul_le_mul_of_nonneg_left hsum (show 0 ≤ (q+1)/2 by linarith)
      have hm' := mul_le_mul_of_nonneg_left hlog (show 0 ≤ (n : ℝ)*q by positivity)
      have hB := (le_div_iff₀ hn').mp hR'
      change n * (logPeak q + log (u t)) - (q+1)/2 * ∑ i, loss (w t) ((x i-c t)*u t) ≤ _
      nlinarith only [hm, hm', hB]

private theorem collapse_trace (x : Fin n → ℝ) (y q w u : ℝ) :
    logLik x q w (y,u) = logAlongAtom x y q w 0 u := by
  simp [logLik, loss, logAlongAtom]

/-- With no negative exponent, a superlevel strictly above every critical
collapse height is compact in the finite location and inverse-width chart. -/
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q w B : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) (hB : 0 < B)
    (he : ∀ y, 0 ≤ TDist.exponent x y q)
    (hcrit : ∀ y, TDist.exponent x y q = 0 → exp (collapseLogHeight x y q w 0) < B) :
    IsCompact {p ∈ domain | B ≤ value x q w p} := by
  apply IsSeqCompact.isCompact
  intro p hp
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1, (p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let u := fun j ↦ (p (φ j)).2
  have hpos : ∀ᶠ j in atTop, 0 < u j := Eventually.of_forall fun j ↦ (hp (φ j)).1.2
  have hval : ∀ᶠ j in atTop, B ≤ value x q w (c j,u j) :=
    Eventually.of_forall fun j ↦ (hp (φ j)).2
  have hzero (h : Tendsto (fun j ↦ value x q w (c j,u j)) atTop (𝓝 0)) : False :=
    hB.not_ge (ge_of_tendsto h hval)
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hu : Tendsto (fun j ↦ (u j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  generalize z.1 = zc at hc
  generalize z.2 = zu at hu
  cases zc using EReal.rec with
  | bot =>
    have ht := EReal.tendsto_coe_nhds_bot_iff.mp hc
    exact (hzero (remote_ends x hn hq (.of_forall fun _ ↦ hw) hpos (.inr
      (tendsto_atTop.mpr fun a ↦ (ht.eventually_le_atBot (-a)).mono
        fun _ h ↦ (neg_le_abs _).trans' (by linarith))))).elim
  | top =>
    have ht := EReal.tendsto_coe_nhds_top_iff.mp hc
    exact (hzero (remote_ends x hn hq (.of_forall fun _ ↦ hw) hpos (.inr
      (tendsto_atTop.mpr fun a ↦ (ht.eventually_ge_atTop a).mono
        fun _ h ↦ h.trans (le_abs_self _))))).elim
  | coe y =>
    have hy := EReal.tendsto_coe.mp hc
    cases zu using EReal.rec with
    | bot =>
      obtain ⟨j,hj,hj'⟩ := (hpos.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hu).eventually_le_atBot 0)).exists
      exact (hj.not_ge hj').elim
    | top =>
      obtain ⟨g,hg,hg'⟩ := collapse_envelope x y q w hq hw hy
        (EReal.tendsto_coe_nhds_top_iff.mp hu)
      rcases (he y).eq_or_lt with hEq | hlt
      · have hh := (continuous_exp.continuousAt.tendsto.comp hg).eventually
          (gt_mem_nhds (hcrit y hEq.symm))
        obtain ⟨j,hj,hj',hj''⟩ := (hval.and (hg'.and hh)).exists
        rw [← hEq, neg_zero, zero_mul, zero_add] at hj'
        exact (hj''.not_ge (hj.trans (exp_le_exp.mpr hj'))).elim
      · have hh := (tendsto_log_atTop.comp (EReal.tendsto_coe_nhds_top_iff.mp hu)).const_mul_atTop_of_neg
          (neg_lt_zero.mpr hlt)
        exact (hzero (tendsto_exp_atBot.comp (tendsto_atBot.2 fun a ↦
          (hg'.and ((hh.atBot_add hg).eventually_le_atBot a)).mono
            fun _ ht ↦ ht.1.trans ht.2))).elim
    | coe a =>
      have ha := EReal.tendsto_coe.mp hu
      have ha' := ge_of_tendsto ha (hpos.mono fun _ h ↦ h.le)
      rcases ha'.eq_or_lt with hEq | ha₀
      · subst a
        exact (hzero (remote_ends x hn hq (.of_forall fun _ ↦ hw) hpos (.inl ha))).elim
      · have hd : (y,a) ∈ domain := ⟨mem_univ _, ha₀⟩
        have hlim : Tendsto (p ∘ φ) atTop (𝓝 (y,a)) := hy.prodMk_nhds ha
        have hl := continuous_exp.comp_continuousOn (logLik_continuousOn x q w)
        have hv := ((hl (y,a) hd).tendsto).comp
          (tendsto_nhdsWithin_iff.mpr ⟨hlim, Eventually.of_forall fun j ↦ (hp (φ j)).1⟩)
        exact ⟨(y,a), ⟨hd, ge_of_tendsto hv hval⟩, φ, hφ, hlim⟩


private theorem hasDerivAt_oneSide {s : ℝ} (hs : 0 < s) (r : ℝ) :
    HasDerivAt (fun z : ℝ ↦ log (1+(z/s)^2)) (2*r/(s^2+r^2)) r := by
  have h₀ := (((hasDerivAt_id r).div_const s).pow 2).const_add (1 : ℝ)
  have h₁ : 1 + ((fun x : ℝ ↦ id x / s)^2) r ≠ 0 := by
    change 1 + (r/s)^2 ≠ 0
    positivity
  have h := h₀.log h₁
  convert h using 1
  · rfl
  · simp only [Pi.pow_apply,id_eq,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    have hh : s^2+r^2 ≠ 0 := (add_pos_of_pos_of_nonneg (pow_pos hs _) (sq_nonneg _)).ne'
    have hh' : 1+(r/s)^2 ≠ 0 := by positivity
    field_simp [hs.ne',hh,hh']

private theorem hasDerivAt_side {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) (r : ℝ) :
    HasDerivAt (fun z : ℝ ↦ log (1+(z/side w z)^2)) (2*r/((side w r)^2+r^2)) r := by
  rcases lt_trichotomy r 0 with hr | rfl | hr
  · rw [show side w r = w from ite_eq_left hr]
    apply (hasDerivAt_oneSide hw.1 r).congr_of_eventuallyEq
    filter_upwards [gt_mem_nhds hr] with z hz
    rw [show side w z = w from ite_eq_left hz]
  · have hL : HasDerivWithinAt (fun z : ℝ ↦ log (1+(z/side w z)^2)) 0 (Iic 0) 0 := by
      have hh := (hasDerivAt_oneSide hw.1 0).hasDerivWithinAt (s := Iic (0 : ℝ))
      simp only [mul_zero, zero_div] at hh
      apply hh.congr_of_mem _ (by simp)
      intro z hz
      rcases lt_or_eq_of_le hz with h | rfl
      · rw [show side w z = w from ite_eq_left h]
      · simp
    have hR : HasDerivWithinAt (fun z : ℝ ↦ log (1+(z/side w z)^2)) 0 (Ici 0) 0 := by
      have hh := (hasDerivAt_oneSide (sub_pos.mpr hw.2) 0).hasDerivWithinAt (s := Ici (0 : ℝ))
      simp only [mul_zero,zero_div] at hh
      apply hh.congr_of_mem _ (by simp)
      intro z hz
      rw [show side w z = 1-w from ite_eq_right (not_lt_of_ge hz)]
    simpa only [Iic_union_Ici,hasDerivWithinAt_univ,mul_zero,zero_div] using hL.union hR
  · rw [show side w r = 1-w from ite_eq_right hr.not_gt]
    apply (hasDerivAt_oneSide (sub_pos.mpr hw.2) r).congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds hr] with z hz
    rw [show side w z = 1-w from ite_eq_right hz.not_gt]

private theorem differentiableAt_logLik (x : Fin n → ℝ) (q w : ℝ)
    (hw : w ∈ Ioo (0 : ℝ) 1) (p : ℝ × ℝ) (hp : p ∈ domain) :
    DifferentiableAt ℝ (logLik x q w) p := by
  unfold logLik
  have hlog : DifferentiableAt ℝ (fun z : ℝ × ℝ ↦ log z.2) p :=
    differentiableAt_snd.log (show 0 < p.2 from hp.2).ne'
  refine ((differentiableAt_const _).add hlog).const_mul _ |>.sub ?_
  apply DifferentiableAt.const_mul
  apply DifferentiableAt.fun_sum
  intro i _
  exact (hasDerivAt_side hw _).differentiableAt.comp p (by fun_prop)

private theorem max_of_witness (x : Fin n → ℝ) (hn : 0 < n) {q w : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) (he : ∀ y, 0 ≤ TDist.exponent x y q)
    {p : ℝ × ℝ} (hp : p ∈ domain)
    (h : ∀ y, TDist.exponent x y q = 0 → exp (collapseLogHeight x y q w 0) ≤ value x q w p) :
    ∃ z ∈ domain, IsMaxOn (value x q w) domain z := by
  by_cases hm : IsMaxOn (value x q w) domain p
  · exact ⟨p,hp,hm⟩
  · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
    push Not at hm
    obtain ⟨a,ha,hpa⟩ := hm
    let K := {z ∈ domain | value x q w a ≤ value x q w z}
    have hK : IsCompact K := superlevel_compact x hn hq hw (exp_pos _) he
      (fun y hy ↦ (h y hy).trans_lt hpa)
    have hc := continuous_exp.comp_continuousOn (logLik_continuousOn x q w)
    obtain ⟨z,hz,hzm⟩ := hK.exists_isMaxOn ⟨a,ha,le_rfl⟩ (hc.mono fun _ h ↦ h.1)
    exact ⟨z,hz.1,fun b hb ↦ if h : value x q w a ≤ value x q w b then hzm ⟨hb,h⟩
      else (le_of_not_ge h).trans hz.2⟩

private theorem negative_diverges (x : Fin n → ℝ) (y q w : ℝ)
    (hw : w ∈ Ioo (0 : ℝ) 1) (h : TDist.exponent x y q < 0) :
    Tendsto (fun u ↦ value x q w (y,u)) atTop atTop := by
  simpa only [value, collapse_trace, Function.comp_def] using
    tendsto_exp_atTop.comp ((collapse_cases x y q w 0 hw).1 h)

private theorem critical_trace (x : Fin n → ℝ) (y q w : ℝ)
    (hw : w ∈ Ioo (0 : ℝ) 1) (h : TDist.exponent x y q = 0) :
    Tendsto (fun u ↦ value x q w (y,u)) atTop (𝓝 (exp (collapseLogHeight x y q w 0))) := by
  simpa only [value, collapse_trace] using ((collapse_cases x y q w 0 hw).2.2 h).2

/-- At fixed shape and skew, attainment requires a bounded envelope and a
finite score zero at least as high as all critical collapse heights.
The derivative is taken in join and inverse denominator width coordinates. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q w : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    (∃ p ∈ domain, IsMaxOn (value x q w) domain p) ↔
      (∀ y, 0 ≤ TDist.exponent x y q) ∧
      ∃ p ∈ domain, DifferentiableAt ℝ (logLik x q w) p ∧ fderiv ℝ (logLik x q w) p = 0 ∧
        ∀ y, TDist.exponent x y q = 0 → exp (collapseLogHeight x y q w 0) ≤ value x q w p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hle : ∀ᶠ u : ℝ in atTop, ∀ y, value x q w (y,u) ≤ value x q w p :=
      (eventually_gt_atTop 0).mono fun u hu y ↦ hm (show (y,u) ∈ domain from ⟨mem_univ _,hu⟩)
    refine ⟨?_,p,hp,differentiableAt_logLik x q w hw p hp,?_,?_⟩
    · intro y
      by_contra! hy
      obtain ⟨u,hu,hu'⟩ := (hle.and ((negative_diverges x y q w hw hy).eventually_gt_atTop
        (value x q w p))).exists
      exact hu'.not_ge (hu y)
    · have hLog : IsMaxOn (logLik x q w) domain p := fun z hz ↦ exp_le_exp.mp (hm hz)
      have ho : IsOpen domain := isOpen_univ.prod isOpen_Ioi
      exact (hLog.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero
    · intro y hy
      exact le_of_tendsto (critical_trace x y q w hw hy) (hle.mono fun _ h ↦ h y)
  · rintro ⟨he,p,hp,_,_,h⟩
    exact max_of_witness x hn hq hw he hp h

/-- The only potentially nonzero excluded end is collapse at an atom.
A negative exponent is exactly the unbounded case, a positive exponent
forces zero, and the critical product height is sharp under a moving join. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q w : ℝ}
    (hq : 2 < q) (hw : w ∈ Ioo (0 : ℝ) 1) :
    ((¬ BddAbove (value x q w '' domain)) ↔ ∃ y, TDist.exponent x y q < 0) ∧
    (∀ {ι : Type} {l : Filter ι} {c u : ι → ℝ}, (∀ᶠ t in l, 0 < u t) →
      (Tendsto u l (𝓝 0) ∨ Tendsto (fun t ↦ |c t|) l atTop) →
      Tendsto (fun t ↦ value x q w (c t,u t)) l (𝓝 0)) ∧
    (∀ y, (TDist.exponent x y q < 0 → Tendsto (fun u ↦ value x q w (y,u)) atTop atTop) ∧
      ∀ {ι : Type} {l : Filter ι} {c u : ι → ℝ}, Tendsto c l (𝓝 y) → Tendsto u l atTop →
      (0 < TDist.exponent x y q → Tendsto (fun t ↦ value x q w (c t,u t)) l (𝓝 0)) ∧
      (TDist.exponent x y q = 0 →
        Tendsto (fun u ↦ value x q w (y,u)) atTop (𝓝 (exp (collapseLogHeight x y q w 0))) ∧
        ∀ B > exp (collapseLogHeight x y q w 0), ∀ᶠ t in l, value x q w (c t,u t) < B)) := by
  refine ⟨?_,fun hu he ↦ remote_ends x hn hq (.of_forall fun _ ↦ hw) hu he,?_⟩
  · constructor
    · intro hub
      by_contra! h
      by_cases hwit : ∃ p ∈ domain, ∀ y, TDist.exponent x y q = 0 →
          exp (collapseLogHeight x y q w 0) ≤ value x q w p
      · obtain ⟨p,hp,hp'⟩ := hwit
        obtain ⟨z,hz,hm⟩ := max_of_witness x hn hq hw h hp hp'
        exact hub ⟨value x q w z, by rintro _ ⟨a,ha,rfl⟩; exact hm ha⟩
      · push Not at hwit
        apply hub
        refine ⟨∑ i, exp (collapseLogHeight x (x i) q w 0), ?_⟩
        rintro _ ⟨p,hp,rfl⟩
        obtain ⟨y,hy,hlt⟩ := hwit p hp
        have hpos : 0 < TDist.multiplicity x y := by
          by_contra! hzero
          have hn' : (0 : ℝ) < n := by exact_mod_cast hn
          unfold TDist.exponent at hy
          rw [Nat.eq_zero_of_le_zero hzero, Nat.cast_zero, sub_zero, sub_zero] at hy
          exact (mul_pos (by linarith : 0 < q) hn').ne' hy
        obtain ⟨i,hi⟩ := Finset.card_pos.mp hpos
        apply hlt.le.trans
        rw [← (Finset.mem_filter.mp hi).2]
        exact Finset.single_le_sum (f := fun j ↦ exp (collapseLogHeight x (x j) q w 0))
          (fun _ _ ↦ exp_nonneg _) (Finset.mem_univ i)
    · rintro ⟨y,hy⟩ ⟨B,hB⟩
      obtain ⟨u,hu,hbad⟩ := ((eventually_gt_atTop 0).and
        ((negative_diverges x y q w hw hy).eventually_gt_atTop B)).exists
      exact hbad.not_ge (hB ⟨(y,u),⟨mem_univ _,hu⟩,rfl⟩)
  · intro y
    refine ⟨negative_diverges x y q w hw,?_⟩
    intro ι l c u hc hu
    obtain ⟨g,hg,hbound⟩ := collapse_envelope x y q w hq hw hc hu
    constructor
    · intro he
      have ht := (tendsto_log_atTop.comp hu).const_mul_atTop_of_neg (neg_lt_zero.mpr he)
      exact tendsto_exp_atBot.comp (tendsto_atBot.2 fun a ↦
        (hbound.and ((ht.atBot_add hg).eventually_le_atBot a)).mono fun _ h ↦ h.1.trans h.2)
    · intro he
      refine ⟨critical_trace x y q w hw he, ?_⟩
      intro B hB
      have ht := (continuous_exp.continuousAt.tendsto.comp hg).eventually (gt_mem_nhds hB)
      filter_upwards [hbound,ht] with t h h'
      rw [he, neg_zero, zero_mul, zero_add] at h
      exact (exp_le_exp.mpr h).trans_lt h'

end
end UnivariateML.SS3HeldShapeSkew

end
