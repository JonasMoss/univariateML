module

public import UnivariateML.Family.SS3HeldMomentsShape
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Sequences
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Skew Student with shape and standard deviation held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldShapeSd

open SS3HeldShapeSkew SS3HeldMomentsShape TwoPieceStudent

noncomputable section

variable {n : ℕ}

def broadValue (x : Fin n → ℝ) (q c u : ℝ) : ℝ :=
  exp (n * (logPeak q + log u) - (q+1)/2 * ∑ i, log (1+((x i-c)*u)^2))

def rightHalf (x : Fin n → ℝ) (q c u : ℝ) : ℝ :=
  if ∀ i, c ≤ x i then broadValue x q c u else 0

private theorem continuousAt_broadValue (x : Fin n → ℝ) (q : ℝ) {p : ℝ × ℝ}
    (hu : 0 < p.2) :
    ContinuousAt (fun t : ℝ × ℝ ↦ broadValue x q t.1 t.2) p := by
  unfold broadValue
  have hlog : ContinuousAt (fun t : ℝ × ℝ ↦ log t.2) p :=
    continuous_snd.continuousAt.log hu.ne'
  have hsum : Continuous (fun t : ℝ × ℝ ↦ ∑ i, log (1+((x i-t.1)*t.2)^2)) := by
    apply continuous_finsetSum
    intro i _
    exact Continuous.log (by fun_prop) (fun _ ↦ by positivity)
  exact continuous_exp.continuousAt.comp
    (((hlog.const_add _).const_mul _).sub (hsum.continuousAt.const_mul _))

private theorem broadValue_mono (x : Fin n → ℝ) {q c b u : ℝ}
    (hq : 2 < q) (hu : 0 < u) (hcb : c ≤ b) (hb : ∀ i, b ≤ x i) :
    broadValue x q c u ≤ broadValue x q b u := by
  unfold broadValue
  apply exp_le_exp.mpr
  apply sub_le_sub_left
  apply mul_le_mul_of_nonneg_left _ (by linarith)
  apply Finset.sum_le_sum
  intro i _
  apply log_le_log (by positivity)
  apply add_le_add_right
  exact pow_le_pow_left₀ (mul_nonneg (sub_nonneg.mpr (hb i)) hu.le)
    (mul_le_mul_of_nonneg_right (sub_le_sub_left hcb _) hu.le) 2

private theorem loss_bound_right {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1)
    (hh : w ≤ 1-w) (r : ℝ) : log (1+(r/(1-w))^2) ≤ loss w r := by
  unfold loss side
  split
  · apply log_le_log (by positivity)
    rw [div_pow, div_pow]
    exact add_le_add_right (div_le_div_of_nonneg_left (sq_nonneg _)
      (sq_pos_of_pos hw.1) (pow_le_pow_left₀ hw.1.le hh 2)) _
  · rfl

theorem value_reflect (x : Fin n → ℝ) (q w c u : ℝ) :
    value (fun i ↦ -x i) q (1-w) (-c,u) = value x q w (c,u) := by
  have hl (r : ℝ) : loss (1-w) (-r) = loss w r := by
    rcases lt_trichotomy r 0 with h | rfl | h
    · have hn : ¬ -r < 0 := by linarith
      simp [loss,side,h,hn,neg_div]
    · simp [loss]
    · have hn : -r < 0 := by linarith
      simp [loss,side,h.not_gt,hn,neg_div]
  unfold value logLik
  simp only [show ∀ a b : ℝ, -a - -b = -(a-b) by intros; ring, neg_mul,hl]

/-- The sharp upper height at a finite join on the right-half boundary,
with zero for any observation outside support. The bound holds for jointly
moving joins and widths, including contacts reached on the thin side. -/
theorem right_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {q c₀ u₀ : ℝ}
    (hq : 2 < q) (hu₀ : 0 < u₀) {c u w : ι → ℝ}
    (hc : Tendsto c l (𝓝 c₀)) (hu : Tendsto u l (𝓝 u₀))
    (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightHalf x q c₀ u₀, ∀ᶠ t in l, value x q (w t) (c t,u t) < B := by
  intro B hB
  have hw' := tendsto_nhdsWithin_iff.mp hw
  have hU : Tendsto (fun t ↦ n * (logPeak q + log (u t))) l
      (𝓝 (n * (logPeak q + log u₀))) :=
    (((continuousAt_log hu₀.ne').tendsto.comp hu).const_add _).const_mul _
  let r (i : Fin n) (t : ι) := (x i-c t)*u t
  have hR (i : Fin n) : Tendsto (r i) l (𝓝 ((x i-c₀)*u₀)) :=
    ((tendsto_const_nhds (x := x i)).sub hc).mul hu
  by_cases hs : ∀ i, c₀ ≤ x i
  · rw [rightHalf, ite_eq_left hs] at hB
    have h1 : Tendsto (fun t ↦ 1-w t) l (𝓝 1) := by
      simpa only [sub_zero] using (tendsto_const_nhds (x := (1 : ℝ))).sub hw'.1
    have hterm (i : Fin n) : Tendsto (fun t ↦ log (1+(r i t/(1-w t))^2)) l
        (𝓝 (log (1+((x i-c₀)*u₀)^2))) := by
      have hr : Tendsto (fun t ↦ r i t/(1-w t)) l (𝓝 ((x i-c₀)*u₀)) := by
        have hh := (hR i).div h1 one_ne_zero
        rw [div_one] at hh
        exact hh
      exact (continuousAt_log (by positivity)).tendsto.comp ((hr.pow 2).const_add 1)
    have hlim := continuous_exp.continuousAt.tendsto.comp
      (hU.sub ((tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).const_mul ((q+1)/2)))
    have hlt := hlim.eventually (gt_mem_nhds hB)
    filter_upwards [hw'.2,hw'.1.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/2)),hlt]
      with t ht ht' hlt
    apply lt_of_le_of_lt _ hlt
    apply exp_le_exp.mpr
    apply sub_le_sub_left
    apply mul_le_mul_of_nonneg_left _ (by linarith)
    exact Finset.sum_le_sum (fun i _ ↦ loss_bound_right ht (by linarith) _)
  · rw [rightHalf, ite_eq_right hs] at hB
    push Not at hs
    obtain ⟨i,hi⟩ := hs
    have hr : (x i-c₀)*u₀ < 0 := mul_neg_of_neg_of_pos (sub_neg.mpr hi) hu₀
    have hwi : Tendsto w l (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hw'.1,hw'.2.mono fun _ h ↦ h.1⟩
    have hf : Tendsto (fun t ↦ log (1+(r i t/w t)^2)) l atTop := by
      have hm := ((hR i).pow 2).pos_mul_atTop (sq_pos_of_ne_zero hr.ne)
        ((tendsto_pow_atTop (by decide : (2 : ℕ) ≠ 0)).comp hwi.inv_tendsto_nhdsGT_zero)
      apply (tendsto_log_atTop.comp (tendsto_atTop_add_const_left l 1 hm)).congr
      intro t
      simp only [Function.comp_apply, Pi.inv_apply, div_eq_mul_inv, mul_pow]
    have hterm : Tendsto (fun t ↦ loss (w t) (r i t)) l atTop := by
      apply hf.congr'
      filter_upwards [(hR i).eventually (gt_mem_nhds hr)] with t ht
      simp [loss,side,ht]
    have hsum : Tendsto (fun t ↦ ∑ j, loss (w t) (r j t)) l atTop :=
      tendsto_atTop_mono (fun t ↦ Finset.single_le_sum (f := fun j ↦ loss (w t) (r j t))
        (fun j _ ↦ log_nonneg (le_add_of_nonneg_right (sq_nonneg _))) (Finset.mem_univ i)) hterm
    have hlim : Tendsto (fun t ↦ value x q (w t) (c t,u t)) l (𝓝 0) := by
      apply tendsto_exp_atBot.comp
      exact (hU.add_atBot (hsum.const_mul_atTop_of_neg (show -((q+1)/2) < 0 by linarith))).congr
        fun _ ↦ by unfold logLik; dsimp [r]; ring
    exact hlim.eventually (gt_mem_nhds hB)

theorem right_half_trace {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) {q c u₀ : ℝ}
    (hs : ∀ i, c ≤ x i) (hu₀ : 0 < u₀) {u w : ι → ℝ}
    (hu : Tendsto u l (𝓝 u₀)) (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    Tendsto (fun t ↦ value x q (w t) (c,u t)) l (𝓝 (broadValue x q c u₀)) := by
  have hw' := tendsto_nhdsWithin_iff.mp hw
  have h1 : Tendsto (fun t ↦ u t / (1-w t)) l (𝓝 u₀) := by
    have hh : Tendsto (fun t ↦ 1-w t) l (𝓝 1) := by
      simpa only [sub_zero] using (tendsto_const_nhds (x := (1 : ℝ))).sub hw'.1
    have hm := hu.div hh one_ne_zero
    rwa [div_one] at hm
  have hU : Tendsto (fun t ↦ n * (logPeak q + log (u t))) l
      (𝓝 (n * (logPeak q + log u₀))) :=
    (((continuousAt_log hu₀.ne').tendsto.comp hu).const_add _).const_mul _
  have hterm (i : Fin n) : Tendsto (fun t ↦ log (1+((x i-c)*(u t/(1-w t)))^2)) l
      (𝓝 (log (1+((x i-c)*u₀)^2))) :=
    (continuousAt_log (by positivity)).tendsto.comp (((h1.const_mul (x i-c)).pow 2).const_add 1)
  apply (continuous_exp.continuousAt.tendsto.comp
    (hU.sub ((tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).const_mul ((q+1)/2)))).congr'
  filter_upwards [hu.eventually (lt_mem_nhds hu₀)] with t ht
  unfold value logLik
  simp_rw [loss,side,ite_eq_right (not_lt_of_ge (mul_nonneg (sub_nonneg.mpr (hs _)) ht.le))]
  simp only [Function.comp_apply, mul_div_assoc]

def low (x : Fin n → ℝ) (hn : 0 < n) : ℝ :=
  (Finset.univ.image x).min' ⟨x ⟨0,hn⟩, Finset.mem_image_of_mem x (Finset.mem_univ _)⟩

private theorem low_le (x : Fin n → ℝ) (hn : 0 < n) (i : Fin n) : low x hn ≤ x i :=
  Finset.min'_le _ _ (Finset.mem_image_of_mem x (Finset.mem_univ i))

private theorem le_low (x : Fin n → ℝ) (hn : 0 < n) {c : ℝ} (hc : ∀ i, c ≤ x i) :
    c ≤ low x hn := by
  have h := Finset.min'_mem (Finset.univ.image x)
    ⟨x ⟨0,hn⟩, Finset.mem_image_of_mem x (Finset.mem_univ _)⟩
  obtain ⟨i,_,hi⟩ := Finset.mem_image.mp h
  have he : x i = low x hn := hi
  rw [← he]
  exact hc i

def halfPeak (x : Fin n → ℝ) (hn : 0 < n) (q σ : ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  broadValue y q (low y hn) (inverseWidth q σ 0)

def objective (x : Fin n → ℝ) (q σ : ℝ) (p : ℝ × ℝ) : ℝ :=
  value x q p.2 (p.1, inverseWidth q σ p.2)

def domain : Set (ℝ × ℝ) := univ ×ˢ Ioo 0 1

private theorem width_pos {q σ w : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Icc (0 : ℝ) 1) : 0 < inverseWidth q σ w :=
  div_pos (sqrt_pos.2 (varianceFraction_pos hq hw)) hσ

private theorem width_limit {ι : Type*} {l : Filter ι} {w : ι → ℝ} {q σ a : ℝ}
    (hw : Tendsto w l (𝓝 a)) : Tendsto (fun t ↦ inverseWidth q σ (w t)) l
      (𝓝 (inverseWidth q σ a)) := by
  have hc : Continuous (inverseWidth q σ) := by unfold inverseWidth varianceFraction; fun_prop
  exact hc.continuousAt.tendsto.comp hw

private theorem width_reflect (q σ w : ℝ) : inverseWidth q σ (1-w) = inverseWidth q σ w := by
  unfold inverseWidth
  congr 2
  unfold varianceFraction
  ring

private theorem reflect_tendsto {ι : Type*} {l : Filter ι} {w : ι → ℝ}
    (hw : Tendsto w l (𝓝[Ioo 0 1] 1)) :
    Tendsto (fun t ↦ 1-w t) l (𝓝[Ioo 0 1] 0) := by
  obtain ⟨h,h'⟩ := tendsto_nhdsWithin_iff.mp hw
  exact tendsto_nhdsWithin_iff.mpr ⟨by
      simpa only [sub_self] using (tendsto_const_nhds (x := (1 : ℝ))).sub h,
    h'.mono fun _ ht ↦ ⟨sub_pos.mpr ht.2,sub_lt_self _ ht.1⟩⟩

private theorem rightHalf_le_peak (x : Fin n → ℝ) (hn : 0 < n) {q σ c : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) :
    rightHalf x q c (inverseWidth q σ 0) ≤ halfPeak x hn q σ false := by
  by_cases h : ∀ i, c ≤ x i
  · rw [rightHalf, ite_eq_left h]
    exact broadValue_mono x hq (width_pos hq hσ (by norm_num)) (le_low x hn h) (low_le x hn)
  · rw [rightHalf, ite_eq_right h]
    exact exp_nonneg _

/-- Every finite join at a skew boundary is capped by the supporting
extreme's half height. That height is reached along an exact-join path. -/
theorem half_envelope (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (left : Bool) :
    (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
      Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
      ∀ B > halfPeak x hn q σ left, ∀ᶠ t in l, objective x q σ (c t,w t) < B) ∧
    ∃ a : ℝ, (∃ i, x i = a) ∧
      Tendsto (fun w ↦ objective x q σ (a,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfPeak x hn q σ left)) := by
  have hu₀ := width_pos (σ := σ) hq hσ (w := 0) (by norm_num)
  have hlow (y : Fin n → ℝ) : ∃ i, y i = low y hn := by
    have h := Finset.min'_mem (Finset.univ.image y)
      ⟨y ⟨0,hn⟩, Finset.mem_image_of_mem y (Finset.mem_univ _)⟩
    obtain ⟨i,_,hi⟩ := Finset.mem_image.mp h
    exact ⟨i,hi⟩
  cases left
  · refine ⟨?_, low x hn, hlow x, ?_⟩
    · intro ι l c w a hc hw B hB
      exact right_half_upper x hq hu₀ hc (width_limit (tendsto_nhdsWithin_iff.mp hw).1) hw B
        ((rightHalf_le_peak x hn hq hσ).trans_lt hB)
    · exact right_half_trace x (low_le x hn) hu₀ (width_limit (show Tendsto (fun v : ℝ ↦ v) (𝓝[Ioo 0 1] 0) (𝓝 0) from nhdsWithin_le_nhds)) tendsto_id
  · let y := fun i ↦ -x i
    refine ⟨?_, -low y hn, ?_, ?_⟩
    · intro ι l c w a hc hw B hB
      have hw' := reflect_tendsto hw
      have ht := right_half_upper y hq hu₀ hc.neg
        (width_limit (tendsto_nhdsWithin_iff.mp hw').1) hw' B
        ((rightHalf_le_peak y hn hq hσ).trans_lt hB)
      filter_upwards [ht] with t ht
      rw [width_reflect, value_reflect] at ht
      exact ht
    · obtain ⟨i,hi⟩ := hlow y
      exact ⟨i, by have h : -x i = low y hn := hi; linarith⟩
    · have h := right_half_trace (q := q) y (low_le y hn) hu₀ (width_limit (show Tendsto (fun v : ℝ ↦ v) (𝓝[Ioo 0 1] 0) (𝓝 0) from nhdsWithin_le_nhds)) tendsto_id
      apply (h.comp (reflect_tendsto tendsto_id)).congr
      intro w
      simp only [Function.comp_apply,width_reflect,objective]
      simpa only [neg_neg, y, id_eq] using value_reflect x q w (-low y hn) (inverseWidth q σ w)

private theorem differentiableAt_objective (x : Fin n → ℝ) {q σ : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) {p : ℝ × ℝ} (hp : p ∈ domain) :
    DifferentiableAt ℝ (objective x q σ) p := by
  let u := fun t : ℝ × ℝ ↦ inverseWidth q σ t.2
  have hp' : p.2 ∈ Ioo (0 : ℝ) 1 := hp.2
  have hv : 0 < varianceFraction q p.2 := varianceFraction_pos hq ⟨hp'.1.le,hp'.2.le⟩
  have hu : 0 < u p := width_pos hq hσ ⟨hp'.1.le,hp'.2.le⟩
  have hvd : DifferentiableAt ℝ (fun t : ℝ × ℝ ↦ varianceFraction q t.2) p := by
    unfold varianceFraction
    fun_prop
  have hud : DifferentiableAt ℝ u p := by
    change DifferentiableAt ℝ ((fun z : ℝ ↦ sqrt z / σ) ∘
      (fun t : ℝ × ℝ ↦ varianceFraction q t.2)) p
    exact ((hasDerivAt_sqrt hv.ne').div_const σ).differentiableAt.comp p hvd
  let r (i : Fin n) (t : ℝ × ℝ) := (x i-t.1)*u t
  have hr (i) : DifferentiableAt ℝ (r i) p := (differentiableAt_fst.const_sub _).mul hud
  change DifferentiableAt ℝ (fun t ↦ exp (n * (logPeak q + log (u t)) -
    (q+1)/2 * ∑ i, loss t.2 (r i t))) p
  apply differentiable_exp.differentiableAt.comp p
  have hs : DifferentiableAt ℝ (fun t : ℝ × ℝ ↦ ∑ i, loss t.2 (r i t)) p := by
    apply DifferentiableAt.fun_sum
    intro i _
    exact SS3Sides.differentiableAt_loss (hr i) differentiableAt_snd
      hp'.1.ne' (sub_pos.mpr hp'.2).ne'
  have hl := (hasDerivAt_log hu.ne').differentiableAt.comp p hud
  exact ((hl.const_add _).const_mul _).sub (hs.const_mul _)

private theorem location_escapes {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) {c w : ι → ℝ}
    (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) (hc : Tendsto (fun t ↦ |c t|) l atTop) :
    Tendsto (fun t ↦ objective x q σ (c t,w t)) l (𝓝 0) :=
  remote_ends x hn hq hw (hw.mono fun _ h ↦ width_pos hq hσ ⟨h.1.le,h.2.le⟩) (Or.inr hc)


/-- Superlevels above the two half heights are compact in joint join and
skew coordinates. The compactness covers paths that change both. -/
theorem superlevel_compact (x : Fin n → ℝ) (hn : 0 < n) {q σ B : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) (hB : 0 < B)
    (hhalf : ∀ left, halfPeak x hn q σ left < B) :
    IsCompact {p ∈ domain | B ≤ objective x q σ p} := by
  apply IsSeqCompact.isCompact
  intro p hp
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1, (p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let c := fun j ↦ (p (φ j)).1
  let w := fun j ↦ (p (φ j)).2
  have hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).1.2
  have hval : ∀ᶠ j in atTop, B ≤ objective x q σ (c j,w j) :=
    .of_forall fun j ↦ (hp (φ j)).2
  have hzero (h : Tendsto (fun j ↦ objective x q σ (c j,w j)) atTop (𝓝 0)) : False :=
    hB.not_ge (ge_of_tendsto h hval)
  have hc : Tendsto (fun j ↦ (c j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  generalize z.1 = zc at hc
  generalize z.2 = zw at hw
  cases zc using EReal.rec with
  | bot =>
    have ht := EReal.tendsto_coe_nhds_bot_iff.mp hc
    exact (hzero (location_escapes x hn hq hσ hmem (tendsto_atTop.mpr fun a ↦
      (ht.eventually_le_atBot (-a)).mono fun _ h ↦ (neg_le_abs _).trans' (by linarith)))).elim
  | top =>
    have ht := EReal.tendsto_coe_nhds_top_iff.mp hc
    exact (hzero (location_escapes x hn hq hσ hmem (tendsto_atTop.mpr fun a ↦
      (ht.eventually_ge_atTop a).mono fun _ h ↦ h.trans (le_abs_self _)))).elim
  | coe a =>
    have ha := EReal.tendsto_coe.mp hc
    cases zw using EReal.rec with
    | bot =>
      obtain ⟨j, hj, hbad⟩ := (hmem.and
        ((EReal.tendsto_coe_nhds_bot_iff.mp hw).eventually_le_atBot 0)).exists
      exact (hj.1.not_ge hbad).elim
    | top =>
      obtain ⟨j, hj, hbad⟩ := (hmem.and
        ((EReal.tendsto_coe_nhds_top_iff.mp hw).eventually_ge_atTop 1)).exists
      exact (hj.2.not_ge hbad).elim
    | coe b =>
      have hb := EReal.tendsto_coe.mp hw
      have hb' : b ∈ Icc (0 : ℝ) 1 :=
        ⟨ge_of_tendsto hb (hmem.mono fun _ h ↦ h.1.le),
          le_of_tendsto hb (hmem.mono fun _ h ↦ h.2.le)⟩
      have hface (left : Bool) (he : b = (if left then 1 else 0)) : False := by
        have hw' := tendsto_nhdsWithin_iff.mpr ⟨he ▸ hb,hmem⟩
        have hh := (half_envelope x hn hq hσ left).1 ha hw' B (hhalf left)
        obtain ⟨j,hj,hj'⟩ := (hval.and hh).exists
        exact hj'.not_ge hj
      rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hb' with he | he | hb''
      · exact (hface false he).elim
      · exact (hface true he).elim
      · have hd : (a,b) ∈ domain := ⟨mem_univ _,hb''⟩
        have hlim : Tendsto (p ∘ φ) atTop (𝓝 (a,b)) := ha.prodMk_nhds hb
        have hv := (differentiableAt_objective x hq hσ hd).continuousAt.tendsto.comp hlim
        exact ⟨(a,b),⟨hd,ge_of_tendsto hv hval⟩,φ,hφ,hlim⟩

/-- The two supporting half profiles exhaust the potentially positive
excluded ends. Arbitrary diverging joins lose and width collapse is
excluded by the held moments. -/
theorem failure (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    BddAbove (objective x q σ '' domain) ∧
    (∃ a b : ℝ, 0 < a ∧ ∀ w ∈ Icc 0 1,
      a ≤ inverseWidth q σ w ∧ inverseWidth q σ w ≤ b) ∧
    (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ}, (∀ᶠ t in l, w t ∈ Ioo 0 1) →
      Tendsto (fun t ↦ |c t|) l atTop →
      Tendsto (fun t ↦ objective x q σ (c t,w t)) l (𝓝 0)) ∧
    (∀ left : Bool,
      (∀ {ι : Type} {l : Filter ι} {c w : ι → ℝ} {a : ℝ}, Tendsto c l (𝓝 a) →
        Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0)) →
        ∀ B > halfPeak x hn q σ left, ∀ᶠ t in l, objective x q σ (c t,w t) < B) ∧
      ∃ a : ℝ, (∃ i, x i = a) ∧
        Tendsto (fun w ↦ objective x q σ (a,w)) (𝓝[Ioo 0 1] (if left then 1 else 0))
          (𝓝 (halfPeak x hn q σ left))) := by
  have hwidth := (SS3HeldMomentsShape.failure x 0 q σ hq hσ).2.2
  refine ⟨?_,hwidth,location_escapes x hn hq hσ,half_envelope x hn hq hσ⟩
  obtain ⟨a,b,ha,hbound⟩ := hwidth
  refine ⟨exp (n * (logPeak q + log b)), ?_⟩
  rintro _ ⟨p,hp,rfl⟩
  have h : p.2 ∈ Ioo (0 : ℝ) 1 := hp.2
  have hw : p.2 ∈ Icc (0 : ℝ) 1 := ⟨h.1.le,h.2.le⟩
  unfold objective value logLik
  apply exp_le_exp.mpr
  refine (sub_le_self _ (mul_nonneg (by linarith) (Finset.sum_nonneg fun i _ ↦
    log_nonneg (le_add_of_nonneg_right (sq_nonneg _))))).trans ?_
  have hu := width_pos hq hσ hw
  have hn' : (0 : ℝ) ≤ n := by positivity
  exact mul_le_mul_of_nonneg_left
    (add_le_add_right (log_le_log hu (hbound p.2 hw).2) _) hn' 

/-- At held shape and standard deviation, a finite score zero tying or
beating both supporting half heights is equivalent to attainment. -/
theorem criterion (x : Fin n → ℝ) (hn : 0 < n) {q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objective x q σ) domain p) ↔
      BddAbove (objective x q σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x q σ) p = 0 ∧
        ∀ left, halfPeak x hn q σ left ≤ objective x q σ p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have ho : IsOpen domain := isOpen_univ.prod isOpen_Ioo
    refine ⟨(failure x hn hq hσ).1,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,?_⟩
    intro left
    obtain ⟨a,_,ha⟩ := (half_envelope x hn hq hσ left).2
    have hne : (𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0)).NeBot :=
      mem_closure_iff_nhdsWithin_neBot.mp (by
        rw [closure_Ioo zero_ne_one]
        cases left <;> norm_num)
    have hmem : ∀ᶠ w in 𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0), w ∈ Ioo 0 1 :=
      self_mem_nhdsWithin
    exact le_of_tendsto ha (hmem.mono fun w hw ↦ hm (show (a,w) ∈ domain from ⟨mem_univ _,hw⟩))
  · rintro ⟨_,p,hp,_,hhalf⟩
    by_cases hm : IsMaxOn (objective x q σ) domain p
    · exact ⟨p,hp,hm⟩
    · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
      push Not at hm
      obtain ⟨a,ha,hpa⟩ := hm
      let K := {z ∈ domain | objective x q σ a ≤ objective x q σ z}
      have hK : IsCompact K := superlevel_compact x hn hq hσ (exp_pos _)
        (fun left ↦ (hhalf left).trans_lt hpa)
      have hc : ContinuousOn (objective x q σ) K :=
        fun _ hz ↦ (differentiableAt_objective x hq hσ hz.1).continuousAt.continuousWithinAt
      obtain ⟨z,hz,hzm⟩ := hK.exists_isMaxOn ⟨a,ha,le_rfl⟩ hc
      exact ⟨z,hz.1,fun b hb ↦ if h : objective x q σ a ≤ objective x q σ b then hzm ⟨hb,h⟩
        else (le_of_not_ge h).trans hz.2⟩

end
end UnivariateML.SS3HeldShapeSd

end
