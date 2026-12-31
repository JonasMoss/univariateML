module

public import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.MeanInequalitiesPow
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Root increments at a moving power edge or cusp

## Deviations

These estimates treat the power factor and translation alone, with exponent
in (0,1]. The pure power criterion is local. The GED estimate includes tails.
Other smooth factors,
normalization and statistical hypotheses remain separate.
-/
@[expose] public section
open MeasureTheory Real Set
namespace Asymptotics.Intrinsic
variable {x y a : ℝ}

private theorem mul_anchor (hx : 0 < x) (a : ℝ) :
    x ^ (a-1) * x = x ^ a := by
  rw [← rpow_add_one hx.ne',sub_add_cancel]

/-- The sharp secant bound uses distance from the original feature. -/
theorem power_secant (ha : 0 < a) (ha' : a ≤ 1) (hx : 0 < x) (hy : 0 ≤ y) :
    |y ^ a - x ^ a| ≤ x ^ (a-1) * |y-x| := by
  rcases le_total x y with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr (rpow_le_rpow hx.le h ha.le)),
      abs_of_nonneg (sub_nonneg.mpr h),mul_sub,mul_anchor hx]
    have hm := mul_le_mul_of_nonneg_right (rpow_le_rpow_of_nonpos hx h (sub_nonpos.mpr ha')) hy
    rw [mul_anchor (hx.trans_le h)] at hm
    linarith only [hm]
  rw [abs_of_nonpos (sub_nonpos.mpr (rpow_le_rpow hy h ha.le)),
    abs_of_nonpos (sub_nonpos.mpr h),neg_sub,neg_sub,mul_sub,mul_anchor hx]
  apply sub_le_sub_left
  rcases hy.eq_or_lt with he|hp
  · simp [← he,zero_rpow ha.ne']
  rw [← mul_anchor hp a]
  exact mul_le_mul_of_nonneg_right (rpow_le_rpow_of_nonpos hp h (sub_nonpos.mpr ha')) hy

theorem cusp_secant (ha : 0 < a) (ha' : a ≤ 1) (hx : x ≠ 0) (y : ℝ) :
    abs (|y| ^ a - |x| ^ a) ≤ |x| ^ (a-1) * |y-x| :=
  (power_secant ha ha' (abs_pos.mpr hx) (abs_nonneg y)).trans
    (mul_le_mul_of_nonneg_left (abs_abs_sub_abs_le_abs_sub y x) (by positivity))

/-- The bound continues across the support boundary, in either direction. -/
theorem edge_secant (ha : 0 < a) (ha' : a ≤ 1) (hx : x ≠ 0) (y : ℝ) :
    |(max y 0) ^ a - (max x 0) ^ a| ≤ |x| ^ (a-1) * |y-x| := by
  rcases lt_or_gt_of_ne hx with hn|hp
  · rw [max_eq_right hn.le,zero_rpow ha.ne',sub_zero]
    rcases le_or_gt y 0 with hy|hy
    · rw [max_eq_right hy,zero_rpow ha.ne',abs_zero]
      positivity
    rw [max_eq_left hy.le,abs_of_pos (rpow_pos_of_pos hy _),abs_of_neg hn,
      abs_of_pos (sub_pos.mpr (hn.trans hy))]
    have hxy : 0 < -x := neg_pos.mpr hn
    rcases le_total y (-x) with h|h
    · apply (rpow_le_rpow hy.le h ha.le).trans
      rw [← mul_anchor hxy a]
      exact mul_le_mul_of_nonneg_left (by linarith) (by positivity)
    rw [← mul_anchor hy a]
    exact mul_le_mul (rpow_le_rpow_of_nonpos hxy h (sub_nonpos.mpr ha'))
      (by linarith) hy.le (by positivity)
  rw [max_eq_left hp.le,abs_of_pos hp]
  apply (power_secant ha ha' hp (le_max_right y 0)).trans
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  simpa only [max_eq_left hp.le] using abs_max_sub_max_le_abs y x 0

/-- A one-point power bound upgrades to a two-point bound, with the
singularity still at the original feature. Both new centers may move. -/
theorem power_pair {g : ℝ → ℝ} (ha : 1 / 2 ≤ a) (ha' : a ≤ 1)
    (hs : ∀ z : ℝ, z ≠ 0 → ∀ y : ℝ, |g y - g z| ≤ |z| ^ (a-1) * |y-z|)
    (hx : x ≠ 0) (h k : ℝ) :
    (g (x-h) - g (x-k)) ^ 2 ≤
      3 * (|x| ^ (a-1)) ^ 2 * (|h| + |k|) * |h-k| := by
  suffices ho : ∀ u v : ℝ, |x-u| ≤ |x-v| →
      (g (x-u) - g (x-v)) ^ 2 ≤
        3 * (|x| ^ (a-1)) ^ 2 * (|u| + |v|) * |u-v| by
    rcases le_total |x-h| |x-k| with hh|hh
    · exact ho h k hh
    rw [sub_sq_comm,add_comm |h|,abs_sub_comm]
    exact ho k h hh
  intro u v huv
  by_cases hz : x-v = 0
  · have he : x-u = 0 := by simpa [hz] using huv
    rw [hz,he,sub_self,zero_pow (by decide : (2:ℕ) ≠ 0)]
    positivity
  have he := hs (x-v) hz (x-u)
  rw [show x-u-(x-v) = -(u-v) by ring, abs_neg] at he
  have he' := pow_le_pow_left₀ (abs_nonneg _) he 2
  rw [sq_abs,mul_pow,sq |u-v|,← mul_assoc] at he'
  refine he'.trans (mul_le_mul_of_nonneg_right ?_ (abs_nonneg _))
  let b := (a-1)+(a-1)
  have hp := abs_pos.mpr hx
  have hq := abs_pos.mpr hz
  rw [sq (|x-v| ^ _),sq (|x| ^ _),← rpow_add hq,← rpow_add hp]
  have hd : |u-v| ≤ |u| + |v| := abs_sub _ _
  rcases le_total |x| |x-v| with hi|hi
  · have hm := rpow_le_rpow_of_nonpos hp hi (show b ≤ 0 by unfold b; linarith)
    exact mul_le_mul (by change |x-v| ^ b ≤ 3 * |x| ^ b; linarith [rpow_pos_of_pos hp b])
      hd (abs_nonneg _) (by positivity)
  have hm : |x-v| ^ b * |x-v| ≤ |x| ^ b * |x| := by
    rw [← rpow_add_one hq.ne',← rpow_add_one hp.ne']
    exact rpow_le_rpow hq.le hi (by unfold b; linarith)
  have hd' : |u-v| ≤ 2 * |x-v| := by
    rw [show u-v = (x-v)-(x-u) by ring]
    linarith [abs_sub (x-v) (x-u)]
  have ht : |u-v| * |x| ≤ 3 * (|u| + |v|) * |x-v| := by
    have hx' : |x| ≤ |x-v| + |v| := by simpa using abs_add_le (x-v) v
    nlinarith only [mul_le_mul_of_nonneg_left hx' (abs_nonneg (u-v)),
      mul_le_mul_of_nonneg_right hd (abs_nonneg (x-v)),
      mul_le_mul_of_nonneg_right hd' (abs_nonneg v), mul_nonneg (abs_nonneg u) hq.le]
  apply le_of_mul_le_mul_right _ hp
  calc
    _ = |x-v| ^ b * (|u-v| * |x|) := by rw [mul_assoc]
    _ ≤ |x-v| ^ b * (3 * (|u| + |v|) * |x-v|) :=
      mul_le_mul_of_nonneg_left ht (by positivity)
    _ = 3 * (|u| + |v|) * (|x-v| ^ b * |x-v|) := by ring
    _ ≤ 3 * (|u| + |v|) * (|x| ^ b * |x|) :=
      mul_le_mul_of_nonneg_left hm (by positivity)
    _ = _ := by unfold b; ring

/-- The squared anchor is locally integrable on both sides of the feature. -/
theorem anchor_integrable {r : ℝ} (hr : 0 < r) (ha : 1 / 2 < a) :
    IntegrableOn (fun x : ℝ ↦ (|x| ^ (a-1))^2) (Ioo (-r) r) := by
  have hi : IntegrableOn (fun x : ℝ ↦ (|x| ^ (a-1))^2) (Ioo 0 r) := by
    apply ((intervalIntegral.integrableOn_Ioo_rpow_iff (s:=(a-1)+(a-1)) hr).mpr
      (by linarith)).congr_fun _ measurableSet_Ioo
    intro x hx
    dsimp only
    rw [abs_of_pos hx.1,rpow_add hx.1,sq]
  have hp := (intervalIntegrable_iff_integrableOn_Ioo_of_le hr.le).mpr hi
  have hn := (IntervalIntegrable.iff_comp_neg (by finiteness)).mp hp
  simp only [neg_zero,abs_neg] at hn
  exact (intervalIntegrable_iff_integrableOn_Ioo_of_le (by linarith : -r ≤ r)).mp
    (hn.symm.trans hp)

/-- The quantifiers allow a different exceptional set for each displacement. -/
def PowerEnvelope (g : ℝ → ℝ) (r : ℝ) : Prop :=
  ∃ W : ℝ → ℝ, IntegrableOn W (Ioo (-r) r) ∧
    ∀ h : ℝ, |h| ≤ r → ∀ᵐ x ∂volume.restrict (Ioo (-r) r),
      (g (x-h) - g x)^2 ≤ W x * h^2

private theorem of_secant {g : ℝ → ℝ} {r : ℝ} (hr : 0 < r) (ha : 1 / 2 < a)
    (h : ∀ x : ℝ, x ≠ 0 → ∀ y : ℝ, |g y - g x| ≤ |x| ^ (a-1) * |y-x|) :
    PowerEnvelope g r := by
  refine ⟨_,anchor_integrable hr ha,fun t _ ↦ ?_⟩
  filter_upwards [ae_restrict_of_ae (μ:=volume) (volume.ae_ne (0:ℝ))] with x hx
  simpa only [sq_abs,mul_pow,show x-t-x = -t by ring,neg_sq] using
    pow_le_pow_left₀ (abs_nonneg _) (h x hx (x-t)) 2

theorem PowerEnvelope.threshold {g : ℝ → ℝ} {r : ℝ} (H : PowerEnvelope g r)
    (hr : 0 < r) (hg : Continuous g) (hz : g 0 = 0)
    (hp : ∀ x : ℝ, 0 < x → g x = x ^ a) : 1/2 < a := by
  obtain ⟨W,hw,hb⟩ := H
  let I := Set.Icc (-r) r
  let : Nonempty I := ⟨⟨0,by exact ⟨by linarith,hr.le⟩⟩⟩
  obtain ⟨u,hu⟩ := TopologicalSpace.exists_dense_seq I
  have he : IntegrableOn (fun x : ℝ ↦ x ^ ((a-1)+(a-1))) (Ioo 0 r) := by
    have hs : Ioo (0:ℝ) r ⊆ Ioo (-r) r := Ioo_subset_Ioo_left (by linarith)
    apply (hw.mono_set hs).mono' (by fun_prop)
    have hseq (i : ℕ) := ae_restrict_of_ae_restrict_of_subset hs
      (hb (u i) (abs_le.mpr (u i).property))
    filter_upwards [ae_restrict_mem measurableSet_Ioo,ae_all_iff.mpr hseq] with x hx hb'
    have hd : ∀ t : I, (g (x-t.val)-g x)^2 ≤ W x * t.val^2 :=
      fun t ↦ hu.induction_on (p:=fun t ↦ (g (x-t.val)-g x)^2 ≤ W x * t.val^2)
        t (isClosed_le (by fun_prop) (by fun_prop)) hb'
    have h := hd ⟨x,by exact ⟨by linarith [hx.1],hx.2.le⟩⟩
    simp only [sub_self,hz,zero_sub,neg_sq,hp x hx.1] at h
    rw [Real.norm_of_nonneg (rpow_nonneg hx.1.le _)]
    apply le_of_mul_le_mul_right _ (sq_pos_of_pos hx.1)
    rw [rpow_add hx.1,← sq,← mul_pow,mul_anchor hx.1]
    exact h
  linarith [(intervalIntegral.integrableOn_Ioo_rpow_iff hr).mp he]

theorem cusp_envelope_iff {r : ℝ} (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 1) :
    PowerEnvelope (fun x ↦ |x| ^ a) r ↔ 1/2 < a := by
  refine ⟨fun H ↦ H.threshold hr ((continuous_rpow_const ha.le).comp continuous_abs)
    (by simp [zero_rpow ha.ne']) (fun x hx ↦ by rw [abs_of_pos hx]), ?_⟩
  exact fun h ↦ of_secant hr h (fun _ hx ↦ cusp_secant ha ha' hx)

theorem edge_envelope_iff {r : ℝ} (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 1) :
    PowerEnvelope (fun x ↦ (max x 0) ^ a) r ↔ 1/2 < a := by
  refine ⟨fun H ↦ H.threshold hr
    ((continuous_rpow_const ha.le).comp (continuous_id.max continuous_const))
    (by simp [zero_rpow ha.ne']) (fun x hx ↦ by rw [max_eq_left hx.le]), ?_⟩
  exact fun h ↦ of_secant hr h (fun _ hx ↦ edge_secant ha ha' hx)

private theorem exp_diff_le {u v C : ℝ} (hu : exp u ≤ C) (hv : exp v ≤ C) :
    |exp u - exp v| ≤ C * |u-v| := by
  have h (x y : ℝ) (hxy : y ≤ x) (hc : exp x ≤ C) :
      exp x - exp y ≤ C * (x-y) := by
    have ht := mul_le_mul_of_nonneg_left (add_one_le_exp (y-x)) (exp_pos x).le
    rw [← exp_add,add_sub_cancel] at ht
    exact le_trans (show exp x - exp y ≤ exp x * (x-y) by linarith)
      (mul_le_mul_of_nonneg_right hc (sub_nonneg.mpr hxy))
  rcases le_total v u with hvu|huv
  · rw [abs_of_nonneg (sub_nonneg.mpr (exp_le_exp.mpr hvu)),
      abs_of_nonneg (sub_nonneg.mpr hvu)]
    exact h u v hvu hu
  rw [abs_sub_comm,abs_sub_comm u v,abs_of_nonneg (sub_nonneg.mpr (exp_le_exp.mpr huv)),
      abs_of_nonneg (sub_nonneg.mpr huv)]
  exact h v u huv hv

/-- A GED root in centered coordinates, allowing any fixed width and prefactor. -/
noncomputable def gedRoot (K b a x : ℝ) := K * exp (-b * |x| ^ a)

/-- Global in the observation, uniform over a fixed translation interval. -/
theorem gedRoot_pair {r b : ℝ} (hr : 0 < r) (hb : 0 < b) (K : ℝ)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) :
    ∃ W : ℝ → ℝ, Integrable (fun x ↦ W x ^ 2) volume ∧
      ∀ x : ℝ, x ≠ 0 → ∀ h k : ℝ, |h| ≤ r → |k| ≤ r →
        (2 * (gedRoot K b a (x-h) - gedRoot K b a (x-k))) ^ 2 ≤
          W x ^ 2 * (|h| + |k|) * |h-k| := by
  have ha0 : 0 < a := by linarith
  let s := (a-1)+(a-1)
  let F (x : ℝ) := |x| ^ s * exp (-(2*b) * |x| ^ a)
  have hpos : IntegrableOn F (Ioi 0) := by
    apply (integrableOn_rpow_mul_exp_neg_mul_rpow (s:=s) (by unfold s; linarith)
      ha0 (show 0 < 2*b by positivity)).congr_fun _ measurableSet_Ioi
    intro x hx
    simp only [F,abs_of_pos (mem_Ioi.mp hx)]
  have hi : Integrable F volume := by
    rw [← integrableOn_univ,← @Iio_union_Ici _ _ (0 : ℝ),integrableOn_union,
      integrableOn_Ici_iff_integrableOn_Ioi]
    refine ⟨?_,hpos⟩
    rw [← (Measure.measurePreserving_neg (volume : Measure ℝ)).integrableOn_comp_preimage
      (Homeomorph.neg ℝ).measurableEmbedding]
    simpa only [Function.comp_def,neg_preimage,neg_Iio,neg_zero,F,abs_neg] using hpos
  let C := exp (b * r^a)
  let W (x : ℝ) := √(3 * (2 * |K| * C * b)^2 * F x)
  have hw (x : ℝ) : W x ^ 2 = 3 * (2 * |K| * C * b)^2 * F x :=
    sq_sqrt (by unfold F; positivity)
  refine ⟨W,by simp_rw [hw]; exact hi.const_mul _,?_⟩
  intro x hx h k hh hk
  let T := exp (-b * |x| ^ a)
  have hT (h : ℝ) (hh : |h| ≤ r) : exp (-b * |x-h| ^ a) ≤ C*T := by
    have hsub : |x| ^ a ≤ |x-h| ^ a + r^a := by
      have he : |x| ≤ |x-h| + r := by
        simpa using (abs_add_le (x-h) h).trans (add_le_add_right hh |x-h|)
      exact (rpow_le_rpow (abs_nonneg _) he ha0.le).trans
        (rpow_add_le_add_rpow (abs_nonneg _) hr.le ha0.le ha')
    unfold C T
    rw [← exp_add,exp_le_exp]
    nlinarith only [mul_le_mul_of_nonneg_left hsub hb.le]
  have hd := exp_diff_le (hT h hh) (hT k hk)
  unfold T at hd
  rw [← mul_sub,abs_mul,abs_neg,abs_of_pos hb] at hd
  have he : |2*(gedRoot K b a (x-h)-gedRoot K b a (x-k))| ≤
      (2 * |K| * C * b) * T * abs (|x-h|^a - |x-k|^a) := by
    unfold gedRoot
    rw [← mul_sub,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
    refine (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hd (abs_nonneg K))
      (by norm_num : (0:ℝ) ≤ 2)).trans_eq ?_
    unfold T
    ring
  have ht : T^2 = exp (-(2*b)*|x|^a) := by
    unfold T
    rw [sq,← exp_add]
    congr 1
    ring
  have hf : F x = (|x|^(a-1))^2*T^2 := by
    unfold F s
    rw [ht,rpow_add (abs_pos.mpr hx),sq]
  have hp := power_pair (g:=fun z ↦ |z| ^ a) ha.le ha'
    (fun _ hz ↦ cusp_secant ha0 ha' hz) hx h k
  have he' := pow_le_pow_left₀ (abs_nonneg _) he 2
  rw [mul_pow,sq_abs,sq_abs] at he'
  rw [hw,hf]
  exact he'.trans ((mul_le_mul_of_nonneg_left hp (sq_nonneg _)).trans_eq (by ring))

theorem gedRoot_envelope {r b : ℝ} (hr : 0 < r) (hb : 0 < b) (K : ℝ)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) :
    ∃ W : ℝ → ℝ, Integrable W volume ∧ ∀ h : ℝ, |h| ≤ r → ∀ x : ℝ, x ≠ 0 →
      (2 * (gedRoot K b a (x-h) - gedRoot K b a x))^2 ≤ W x * h^2 := by
  obtain ⟨W,hi,hw⟩ := gedRoot_pair hr hb K ha ha'
  refine ⟨_,hi,fun h hh x hx ↦ ?_⟩
  simpa [mul_assoc,← sq] using hw x hx h 0 hh (by simpa using hr.le)

end Asymptotics.Intrinsic
end
