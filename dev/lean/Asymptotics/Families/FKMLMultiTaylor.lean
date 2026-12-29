module

public import Asymptotics.Families.FKMLMixedScore
import all Asymptotics.Families.FKMLFastNear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform Taylor bounds at the mixed fractional edge

## Deviations
Issue #114. The analytic function is applied in the lifted coordinates
that include the positive power of the gap. Taylor expansion is only
in the central coordinates. Differentiating twice costs two log factors,
both absorbed by the positive exponent.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
namespace Asymptotics.FKMLMixed.MultiEdge

private abbrev D := V × ℝ × ℝ
private abbrev P := D × ℝ

def input (k : Bool) (t r g : ℝ) (v : V) : ℝ × ℝ × ℝ × ℝ × ℝ :=
  (t + v 1, r + v 2, g, g ^ (1 / (t + v 1) - 1),
    if k then 1 else (t + v 1) / (t * exp (v 0)))

private def power (t : ℝ) (v : V) := 1 / (t + v 1) - 1
private def liftBase (t g : ℝ) (v : V) : D := (v, g, g ^ power t v)
private def augment (t g : ℝ) (v : V) : P :=
  (liftBase t g v, g ^ power t v * log g)

private def pack (k : Bool) (t r : ℝ) (z : D) : ℝ × ℝ × ℝ × ℝ × ℝ :=
  (t + z.1 1, r + z.1 2, z.2.1, z.2.2,
    if k then 1 else (t + z.1 1) / (t * exp (z.1 0)))

private def jacobian (t : ℝ) (z : P) : V →L[ℝ] D :=
  ContinuousLinearMap.inl ℝ V (ℝ × ℝ) +
    ((ContinuousLinearMap.inr ℝ V (ℝ × ℝ)).comp (ContinuousLinearMap.inr ℝ ℝ ℝ)).comp
      (z.2 • fderiv ℝ (power t) z.1.1)

variable {t r : ℝ}

private theorem smooth_power (ht : 0 < t) : ContDiffAt ℝ 2 (power t) 0 := by
  have ht' : t + (0 : V) 1 ≠ 0 := by simp [ht.ne']
  have h : ContDiffAt ℝ 2 (fun z : V ↦ z 1) 0 :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 1).contDiff.contDiffAt
  exact (contDiffAt_const.div (contDiffAt_const.add h) ht').sub contDiffAt_const

private theorem smooth_pack (k : Bool) (ht : 0 < t) (r : ℝ) :
    ContDiffAt ℝ 2 (pack k t r) 0 := by
  have h (i : Fin 3) : ContDiffAt ℝ 2 (fun z : D ↦ z.1 i) 0 :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).contDiff.contDiffAt.comp
      (f := fun z : D ↦ z.1) 0 contDiffAt_fst
  refine (contDiffAt_const.add (h 1)).prodMk ((contDiffAt_const.add (h 2)).prodMk
    (contDiffAt_snd.fst.prodMk (contDiffAt_snd.snd.prodMk ?_)))
  cases k
  · exact (contDiffAt_const.add (h 1)).div (contDiffAt_const.mul (h 0).exp)
      (mul_ne_zero ht.ne' (exp_pos _).ne')
  exact contDiffAt_const

private theorem smooth_jacobian (ht : 0 < t) : ContDiffAt ℝ 1 (jacobian t) 0 := by
  have h : ContDiffAt ℝ 1 (fun z : P ↦ fderiv ℝ (power t) z.1.1) 0 :=
    ((smooth_power ht).fderiv_right (m := 1) (by norm_num)).comp (f := fun z : P ↦ z.1.1) 0
      (show ContDiffAt ℝ 1 (fun z : P ↦ z.1.1) 0 by fun_prop)
  exact contDiffAt_const.add (contDiffAt_const.clm_comp (contDiffAt_snd.smul h))

private def gpow (t g : ℝ) (v : V) := log g * (g ^ power t v * log g)

private abbrev near := (𝓝 (0 : V)) ×ˢ (𝓝[>] (0 : ℝ))

private theorem limits (ht : t ∈ Ico (1 / 2 : ℝ) 1) :
    Tendsto (fun z : V × ℝ ↦ augment t z.2 z.1) near (𝓝 0) ∧
    Tendsto (fun z : V × ℝ ↦ gpow t z.2 z.1) near (𝓝 0) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ha : 0 < power t 0 := by
    simp only [power, PiLp.zero_apply, add_zero, sub_pos, lt_div_iff₀ ht₀]
    linarith [ht.2]
  have hv : Tendsto (fun z : V × ℝ ↦ z.1) near (𝓝 0) := tendsto_fst
  have hg : Tendsto (fun z : V × ℝ ↦ z.2) near (𝓝[>] 0) := tendsto_snd
  have hf := (smooth_power ht₀).continuousAt.tendsto.comp hv
  have hl := (pl_zero ha).comp (hf.prodMk hg)
  have h := (pa_zero ha).comp (hf.prodMk hg)
  refine ⟨(hv.prodMk_nhds ((hg.mono_right nhdsWithin_le_nhds).prodMk_nhds h)).prodMk_nhds hl, ?_⟩
  have hl' := (pl_zero (half_pos ha)).comp ((hf.div_const 2).prodMk hg)
  have hh := hl'.pow 2
  rw [zero_pow (by decide : 2 ≠ 0)] at hh
  apply hh.congr'
  filter_upwards [hg.eventually self_mem_nhdsWithin] with z hz
  change (z.2 ^ (power t z.1 / 2) * log z.2) ^ 2 = _
  rw [mul_pow, ← rpow_mul_natCast (show 0 ≤ z.2 from le_of_lt hz)]
  push_cast
  rw [div_mul_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0)]
  unfold gpow
  ring

private theorem base_deriv {g : ℝ} {v : V} (hg : 0 < g)
    (h : DifferentiableAt ℝ (power t) v) :
    HasFDerivAt (liftBase t g) (jacobian t (augment t g v)) v := by
  have hd := (hasFDerivAt_id (𝕜 := ℝ) v).prodMk ((hasFDerivAt_const g v).prodMk
    (h.hasFDerivAt.const_rpow hg))
  apply hd.congr_fderiv
  ext x <;> simp [jacobian, augment, liftBase]

private theorem bounded_aug (ht : t ∈ Ico (1 / 2 : ℝ) 1) :
    ∃ C > (0 : ℝ), ∀ᶠ z : V × ℝ in near, DifferentiableAt ℝ (augment t z.2) z.1 ∧
      ‖fderiv ℝ (augment t z.2) z.1‖ ≤ C ∧
      HasFDerivAt (liftBase t z.2) (jacobian t (augment t z.2 z.1)) z.1 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hs := smooth_power ht₀
  have hv : Tendsto (fun z : V × ℝ ↦ z.1) near (𝓝 0) := tendsto_fst
  have hg : Tendsto (fun z : V × ℝ ↦ z.2) near (𝓝[>] 0) := tendsto_snd
  have h₀ := (smooth_jacobian ht₀).continuousAt.tendsto.comp (limits ht).1
  have h₁ := (limits ht).2.smul ((hs.continuousAt_fderiv (by norm_num)).tendsto.comp hv)
  rw [zero_smul] at h₁
  refine ⟨‖jacobian t 0‖ + 1, by positivity, ?_⟩
  filter_upwards [hv.eventually (hs.eventually (by norm_num)), hg.eventually self_mem_nhdsWithin,
    h₀.norm.eventually_lt_const (lt_add_one _), h₁.norm.eventually_lt_const
      (show ‖(0 : V →L[ℝ] ℝ)‖ < 1 by simp)] with z hz hgz h0 h1
  have hp := hz.differentiableAt (by norm_num)
  have ha := base_deriv (show 0 < z.2 from hgz) hp
  have hb := ha.prodMk ((hp.hasFDerivAt.const_rpow hgz).mul_const (log z.2))
  refine ⟨hb.differentiableAt, ?_, ha⟩
  unfold augment
  rw [hb.fderiv, smul_smul]
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro x
  rw [norm_prod_le_iff]
  exact ⟨(ContinuousLinearMap.le_opNorm _ x).trans
    (mul_le_mul_of_nonneg_right h0.le (norm_nonneg x)),
    (ContinuousLinearMap.le_opNorm _ x).trans (mul_le_mul_of_nonneg_right
      (h1.le.trans (le_add_of_nonneg_left (norm_nonneg _))) (norm_nonneg x))⟩

private theorem gradient (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    {H : D → ℝ} (hH : ContDiffAt ℝ 2 H 0) :
    ∃ J : P → V →L[ℝ] ℝ, ContDiffAt ℝ 1 J 0 ∧
      ∀ᶠ z : V × ℝ in near, HasFDerivAt (H ∘ liftBase t z.2) (J (augment t z.2 z.1)) z.1 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  let J := fun z : P ↦ (fderiv ℝ H z.1).comp (jacobian t z)
  have h : ContDiffAt ℝ 1 (fun z : P ↦ fderiv ℝ H z.1) 0 :=
    (hH.fderiv_right (m := 1) (by norm_num)).comp (f := fun z : P ↦ z.1) 0 contDiffAt_fst
  refine ⟨J, h.clm_comp (smooth_jacobian ht₀), ?_⟩
  obtain ⟨_,_,hd⟩ := bounded_aug ht
  have hb : Tendsto (fun z : V × ℝ ↦ liftBase t z.2 z.1) near (𝓝 0) :=
    (limits ht).1.fst_nhds
  filter_upwards [hd, hb.eventually (hH.eventually (by norm_num))] with z hz h
  exact (h.differentiableAt (by norm_num)).hasFDerivAt.comp z.1 hz.2.2

theorem uniform_taylor (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    {F : ℝ × ℝ × ℝ × ℝ × ℝ → ℝ} (hF : AnalyticAt ℝ F (t,r,0,0,1)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ g ∈ Ioo (0 : ℝ) d, ∀ v : V, ‖v‖ ≤ d →
      |F (input k t r g v) - F (input k t r g 0) -
        fderiv ℝ (fun x ↦ F (input k t r g x)) 0 v| ≤ C * ‖v‖ ^ 2 ∧
      ‖input k t r g v - input k t r g 0‖ ≤ C * ‖v‖ := by
  have ht₀ : 0 < t := by linarith [ht.1]
  let A := pack k t r
  have ha := smooth_pack k ht₀ r
  have he : pack k t r 0 = (t,r,0,0,1) := by simp [pack,ht₀.ne']
  have hH : ContDiffAt ℝ 2 (F ∘ A) 0 := by
    apply ContDiffAt.comp 0 _ ha
    rw [he]
    exact hF.contDiffAt
  obtain ⟨J,hJ,hj⟩ := gradient ht hH
  obtain ⟨K,s,hs,hK⟩ := hJ.exists_lipschitzOnWith
  obtain ⟨L,u,hu,hL⟩ := (ha.of_le (show (1 : WithTop ℕ∞) ≤ 2 by norm_num)).exists_lipschitzOnWith
  obtain ⟨B,hB,hb⟩ := bounded_aug ht
  have hlim := (limits ht).1
  obtain ⟨U,hU,W,hW,hw⟩ := eventually_prod_iff.mp
    ((hb.and hj).and ((hlim.eventually hs).and (hlim.fst_nhds.eventually hu)))
  obtain ⟨δ,hδ,hδ'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp hU
  obtain ⟨η,hη,hη'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hW
  let C := (K + L + 1 : ℝ) * B
  refine ⟨C, by unfold C; positivity, min δ η, lt_min hδ hη, fun g hg v hv ↦ ?_⟩
  have hg' := hη' (show g ∈ Ioo (0:ℝ) η from ⟨hg.1,hg.2.trans_le (min_le_right _ _)⟩)
  let S := Metric.closedBall (0 : V) ‖v‖
  have h0 : (0 : V) ∈ S := Metric.mem_closedBall_self (norm_nonneg _)
  have hv' : v ∈ S := by simp [S]
  have h (x : V) (hx : x ∈ S) := hw
    (hδ' (Metric.closedBall_subset_closedBall (hv.trans (min_le_left _ _)) hx)) hg'
  have hc : Convex ℝ S := convex_closedBall _ _
  have hbound (x : V) (hx : x ∈ S) :
      ‖augment t g x - augment t g 0‖ ≤ B * ‖x‖ := by
    simpa using hc.norm_image_sub_le_of_norm_fderiv_le
      (f := augment t g) (𝕜 := ℝ) (fun y hy ↦ (h y hy).1.1.1)
      (fun y hy ↦ (h y hy).1.1.2.1) h0 hx
  have hK' : (K : ℝ) * B ≤ C :=
    mul_le_mul_of_nonneg_right (by linarith [show (0 : ℝ) ≤ L by positivity]) hB.le
  have hL' : (L : ℝ) * B ≤ C :=
    mul_le_mul_of_nonneg_right (by linarith [show (0 : ℝ) ≤ K by positivity]) hB.le
  let T := (F ∘ A) ∘ liftBase t g
  have hd (x : V) (hx : x ∈ S) : HasFDerivAt T (J (augment t g x)) x := (h x hx).1.2
  constructor
  · have hgrad (x : V) (hx : x ∈ S) :
        ‖fderiv ℝ T x - fderiv ℝ T 0‖ ≤ C * ‖v‖ := by
      rw [(hd x hx).fderiv, (hd 0 h0).fderiv]
      have hm : ‖x‖ ≤ ‖v‖ := by simpa [S] using hx
      refine (hK.norm_sub_le (h x hx).2.1 (h 0 h0).2.1).trans ?_
      refine (mul_le_mul_of_nonneg_left (hbound x hx) (by positivity : 0 ≤ (K : ℝ))).trans ?_
      rw [← mul_assoc]
      exact mul_le_mul hK' hm (norm_nonneg x) (by unfold C; positivity)
    have HH := hc.norm_image_sub_le_of_norm_fderiv_le'
      (fun x hx ↦ (hd x hx).differentiableAt) hgrad h0 hv'
    rw [sub_zero, Real.norm_eq_abs, mul_assoc, ← sq] at HH
    exact HH
  refine (hL.norm_sub_le (h v hv').2.2 (h 0 h0).2.2).trans ?_
  have hb' : ‖liftBase t g v - liftBase t g 0‖ ≤ B * ‖v‖ :=
    (norm_fst_le (augment t g v - augment t g 0)).trans (hbound v hv')
  refine (mul_le_mul_of_nonneg_left hb' (by positivity : 0 ≤ (L : ℝ))).trans ?_
  rw [← mul_assoc]
  exact mul_le_mul_of_nonneg_right hL' (norm_nonneg _)

end Asymptotics.FKMLMixed.MultiEdge
