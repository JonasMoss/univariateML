module

public import Asymptotics.Families.FKMLCriticalHeldChart
public import Asymptotics.Families.FKMLCriticalHeldCost
import Asymptotics.Families.FKMLMultiSum
import Asymptotics.Families.FKMLMultiPath
import all Asymptotics.Families.FKMLCriticalMulti
import all Asymptotics.Families.FKMLRegularCone
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint critical FKML laws with location held

## Deviations
Issue #142. The reference endpoint comes from the location-only fit
when it can move. With only the opposite shape free it stays at truth.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {q z : Chart} {f : Free} {R e b : ℝ}

theorem scaled_trial_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1:ℝ) (1/2))
    (hR : 0 < R) (he : e ∈ Ioc (0:ℝ) 1) :
    ∀ᶠ n : ℕ in atTop, ∀ (Y : V) (b : ℝ), Y ∈ cone q.2.1 q.2.2 f → ‖Y‖ ≤ R →
      |b| ≤ 1/4 → 2*|b| ≤ 1-q.2.1 → √(n:ℝ)*|b| ≤ e/4 → (f.active = false → b = 0) →
      ∃ y : V, multiChart false q b y ∈ domain ∩ multiHolds f q ∧
        ‖√(n:ℝ) • y - Y‖ ≤ e ∧ ‖√(n:ℝ) • y‖ ≤ R+1 ∧ ‖y‖ ≤ (R+1)/√(n:ℝ) := by
  have lim (A : ℝ) : Tendsto (fun n : ℕ ↦ A / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hfree : f.loc = true → f.loc = false → f.scale = true ∧ f.fast = true := by
    intro h h'; simp [h] at h'
  filter_upwards [FKMLRegular.shape_recovery hr R, eventually_gt_atTop 0,
    (lim R).eventually (ge_mem_nhds (sub_pos.mpr ht.2)),
    eventually_all.mpr (fun h : f.loc = true ↦ multiChart_trial_closed hq ht hr (hfree h) R),
    (lim R).eventually_lt_const (by norm_num : (0:ℝ) < 1/4),
    (lim (16*R^2)).eventually_lt_const (half_pos he.1)] with n hs hn htop hfree' h1 h2 Y b hy hY hb hbb hb' hf
  let N := √(n:ℝ)
  have hp : 0 < N := sqrt_pos.mpr (by exact_mod_cast hn)
  let v := N⁻¹ • Y
  have hv : ‖v‖ ≤ R/N := by
    rw [show ‖v‖ = ‖Y‖/N by simp [v,norm_smul,abs_of_pos hp,div_eq_inv_mul]]
    exact div_le_div_of_nonneg_right hY hp.le
  have hv' := cone_scale hy (inv_nonneg.mpr hp.le)
  have htrial : ∃ y : V, multiChart false q b y ∈ domain ∩ multiHolds f q ∧
      ‖y-v‖ ≤ 2*|b| + 16*‖v‖^2 := by
    cases hl : f.loc with
    | false =>
      exact held_trial_closed hq ht hl hv'
        (hs _ ((PiLp.norm_apply_le Y 2).trans hY) hy.2.2.2.2) (hv.trans h1.le)
        hb (hv.trans htop) hbb (fun h₁ h₂ ↦ hf (by simp [Free.active, hl, h₁, h₂]))
    | true =>
      refine ⟨v, ?_, by rw [sub_self, norm_zero]; positivity⟩
      simpa only [hl, Bool.not_true] using
        hfree' hl b (by linarith [(abs_le.mp hb).1]) Y hy hY
  obtain ⟨y,hd,hdist⟩ := htrial
  have hsmall : ‖N • y - Y‖ ≤ e := by
    rw [← show N • v = Y from smul_inv_smul₀ hp.ne' Y, ← smul_sub, norm_smul,
      Real.norm_eq_abs,abs_of_pos hp]
    refine (mul_le_mul_of_nonneg_left hdist hp.le).trans ?_
    have h := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hv 2) hp.le
    rw [show N * (R/N)^2 = R^2/N by field_simp] at h
    change 16*R^2/N < e/2 at h2
    rw [mul_div_assoc] at h2
    change N*|b| ≤ e/4 at hb'
    linarith
  have hy' : ‖N • y‖ ≤ R+1 := by linarith [norm_sub_norm_le (N • y) Y,he.2]
  refine ⟨y,hd,hsmall,hy',?_⟩
  rw [norm_smul,Real.norm_eq_abs,abs_of_pos hp] at hy'
  exact (le_div_iff₀' hp).mpr hy'

theorem scaled_distance_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1)
    {N : ℝ} (hp : 0 < N) (he : 16 ≤ e*N) (hb : N*|b| ≤ e/4)
    (hz : z ∈ domain ∩ multiHolds f q)
    (hn : ‖multiCoord false q z‖ ≤ 1/4) (hm : |shift q z| ≤ 1/4) :
    ∃ U ∈ cone q.2.1 q.2.2 f, ‖N • multiCoord false q z - U‖ ≤
      2*|N*(shift q z-b)| + e*(1+‖N • multiCoord false q z‖^2) := by
  have hd' : ∃ u ∈ cone q.2.1 q.2.2 f, ‖multiCoord false q z - u‖ ≤
      2*|shift q z| + 16*‖multiCoord false q z‖^2 := by
    cases hl : f.loc with
    | false => exact held_distance_closed hq ht hl hz hn hm
    | true =>
      refine ⟨multiCoord false q z, ?_, by rw [sub_self, norm_zero]; positivity⟩
      simpa [hl] using multiCoord_mem hq (by linarith [ht.1]) hz (by simp [hl]) 1
  obtain ⟨u,hu,hd⟩ := hd'
  refine ⟨N • u, cone_scale hu hp.le, ?_⟩
  rw [← smul_sub, norm_smul, norm_smul, Real.norm_eq_abs, abs_of_pos hp, abs_mul,abs_of_pos hp]
  have ha : |shift q z| ≤ |shift q z-b| + |b| := by simpa using abs_add_le (shift q z-b) b
  linarith only [mul_le_mul_of_nonneg_left hd hp.le, mul_le_mul_of_nonneg_left ha hp.le,
    mul_le_mul_of_nonneg_right he (mul_nonneg hp.le (sq_nonneg ‖multiCoord false q z‖)),
    hb, mul_nonneg hp.le (abs_nonneg b)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {Q : ℕ → Ω → Chart}

set_option maxHeartbeats 1800000 in
theorem held_limit_and_score (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hl : f.loc = false) (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d false q Q n w))
      atTop (fun z : ℝ × V ↦ (if f.active then z.1 else 0, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) ∧
    TendstoInMeasure P (fun n w ↦
        (displacement d q Q n w, multiError d false q Q n w) -
          (if f.active then reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w else 0,
            project hr f (central s d q n w)))
      atTop (fun _ ↦ 0) := by
  let S := holds none (some q.1.2) (some q.2.1) (some q.2.2)
  have hk : q ∈ S := by simp [S, holds, FKMLGlobal.allowed]
  obtain ⟨M,hM⟩ := Strong.selection hq (FKMLRegular.observed s hq) (holds_closed _ _ _ _) hk
  let B := M.estimate
  have hB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B := by
    filter_upwards [hM] with w hw
    filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn
  have hbase := location_joint s d hq ht hr (fun n ↦ (M.measurable_estimate n).aemeasurable) hB
  have hf : Continuous (fun z : ℝ × V ↦ if f.active then z.1 else 0) := by
    cases f.active <;> simp <;> fun_prop
  have hj := hbase.continuous_comp (hf.prodMk ((project_continuous hr f).comp continuous_snd))
  have hQ (n : ℕ) : AEMeasurable
      (fun w ↦ (displacement d q Q n w, multiError d false q Q n w)) P := by
    refine AEMeasurable.prodMk ?_ (multiError_measurable d false q hm n)
    unfold displacement shift lower unit
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  suffices he : TendstoInMeasure P (fun n w ↦
        (displacement d q Q n w, multiError d false q Q n w) -
          (if f.active then displacement d q B n w else 0, project hr f (central s d q n w)))
      atTop (fun _ ↦ 0) by
    refine ⟨limit_of_sub_tendstoInMeasure hj hQ he, ?_⟩
    have herr := location_error s d hq ht hr (fun n ↦ (M.measurable_estimate n).aemeasurable) hB
    exact replace_location herr he (by intro n w; cases f.active <;> simp [B])
  rw [tendstoInMeasure_iff_norm]
  intro α hα
  let F (n : ℕ) (w : Ω) := (displacement d q Q n w, multiError d false q Q n w) -
    (if f.active then displacement d q B n w else 0, project hr f (central s d q n w))
  suffices ∀ᶠ i in highProbability P, ‖F i.1 i.2‖ < α by
    simpa only [F, Function.comp_apply, sub_zero, not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit hj)
  intro R₁ hR₁
  apply highProbability_of_bounded (boundedInProbability_of_limit hbase)
  intro R₂ hR₂
  let R := R₁ + R₂
  have hR : 0 < R := by unfold R; positivity
  let z := orient d q
  let a := fromSide s d
  have hz := orient_domain d hq
  have htZ : z.2.1 = 1/2 := ht
  have ht' : z.2.1 ∈ Ico (1/2:ℝ) 1 := by rw [htZ]; constructor <;> norm_num
  have hr' : z.2.2 ∈ Icc (-1 : ℝ) 1 := hz.2.2
  refine highProbability_of_ae_imp (separation a hr' hR hα) ?_ ?_
  · intro n
    have hb := hj.forall_aemeasurable n
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le (hbase.forall_aemeasurable n).norm aemeasurable_const).compl.union
    exact (nullMeasurableSet_le hb.norm aemeasurable_const).compl.union
      (nullMeasurableSet_lt ((hQ n).sub hb).norm aemeasurable_const)
  have h : MultiBound false a z := by
    apply multi_bound_closed false a hz ht' hr (.inl rfl)
    intro j hj'
    exact multi_left false hz ht' hr j hj' (multi_path false hz ht' hr j hj')
  obtain ⟨c,hc,hbound⟩ := h (R+1) (by positivity)
  obtain ⟨e,he,A,hA,hcost⟩ := held_cost hr f hc hR hα
  have he0 := he.1
  obtain ⟨δ,hδ,K,hK,hcmp⟩ := hbound e he0
  obtain ⟨ρ,hρ,hcharge⟩ := charge_dominates a hr' hA
  let τ := min (1/4) (min δ ρ)
  have hτ : 0 < τ := by unfold τ; positivity
  have ht0 : 0 < z.2.1 := by rw [htZ]; norm_num
  have hN := (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).eventually
    (eventually_ge_atTop (16/e))
  filter_upwards [multi_coordinates_in false s d f hq ht0 hfit,hfit,hcmp,hcharge,
    trial_at false s d f hq ht' hr (by simp) hfit (R+1),
    pivot_stationary_closed s d false hq ht' hr (B := B) hB, FKMLRegular.sample_interior a]
    with w hconv hw hcw hsw htw href hp
  filter_upwards [hw,hcw,hsw,htw,href,hconv.2.1.eventually (ge_mem_nhds hτ),
    hconv.2.2.eventually (ge_mem_nhds hτ),reference_rates (R := R+1) hK he0 hτ,
    reference_rates (R := R+1) (K := 1) one_pos (show 0 < 2*(e/4)^2 by positivity) hτ,
    scaled_trial_closed (f:=f) hz ht' hr hR he,hN,eventually_gt_atTop 0]
    with n hF hn hs htrial hB' hm' hx' hrate hrate' htr hN hn0 hsep hbase' hboth
  simp only [Function.comp_apply, Prod.norm_def, Real.norm_eq_abs, max_le_iff] at hbase' hboth
  let v := orient d (Q n w)
  let m := shift z v
  let b := if f.active then shift z (orient d (B n w)) else 0
  let Z := central s d q n w
  let Y := project hr f Z
  let x := multiCoord false z v
  let N := √(n:ℝ)
  have hnp : 0 < N := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hbe : criticalRate n * b = (if f.active then displacement d q B n w else 0) := by
    simp [b,displacement,z,mul_ite]
  have hb : |criticalRate n * b| ≤ R := by
    rw [hbe]; exact hboth.1.trans (le_add_of_nonneg_right hR₂.le)
  have hY : ‖Y‖ ≤ R := hboth.2.trans (le_add_of_nonneg_right hR₂.le)
  have hZ : ‖Z‖ ≤ R := hbase'.2.trans (le_add_of_nonneg_left hR₁.le)
  have hb' := hb.trans (show R ≤ R+1 by linarith)
  obtain ⟨hbR,hbτ,hyτ,hbk⟩ := hrate b hb'
  have hbn : N*|b| ≤ e/4 := by
    have hsq := (hrate' b hb').2.2.2
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow,sq_abs,show N^2 = (n:ℝ) from sq_sqrt (by positivity)]
    linarith
  obtain ⟨hclear,hfar⟩ := hsep b hb
  rw [← htZ] at hbR hclear hfar hs
  have hy : Y ∈ cone (1/2) z.2.2 f :=
    (argmax_spec (cone_closed _ _ f) (cone_zero _ _ f)
      (matrixInformation (moments_closed (by constructor <;> norm_num :
        (1/2:ℝ) ∈ Ico (1/2) 1) hr).posDef) Z).1
  simp only [τ,le_min_iff] at hm' hx' hbτ hyτ
  obtain ⟨y,hyD,hTY,hT,hy'⟩ := htr Y b (by rwa [htZ]) hY hbτ.1
    (by linarith [hbτ.1]) hbn (by intro h; simp [b,h])
  have hv : v ∈ domain ∩ multiHolds f z := ⟨orient_domain d hF.1.1,hF.1.2⟩
  obtain ⟨U,hU,hX⟩ := scaled_distance_closed hz ht' hnp
    (by rw [mul_comm]; exact (div_le_iff₀ he0).mp hN) hbn hv hx'.1 hm'.1
  rw [htZ] at hU
  have hdata : MultiData false z (fun i ↦ a.obs i w) n m b x y := by
    refine htrial b hbR ?_ y hy' (by simp) hyD
    by_cases hact : f.active = true
    · obtain ⟨u,hu,hsum⟩ := hB'
      exact ⟨u,by simpa only [b,ite_eq_left hact] using hu,by rw [hsum,mul_zero]⟩
    have h₁ : f.scale = false := by by_contra! he; simp [Free.active,he] at hact
    have h₂ : f.fast = false := by by_contra! he; simp [Free.active,he] at hact
    obtain ⟨hloc,hscale,hfast,_⟩ := multiHolds_iff.mp hv.2
    have hm0 : m = 0 := by simp [m,shift,lower,hloc hl,hscale h₁,hfast h₂]
    exact ⟨fun i ↦ a.obs i w,fun i _ ↦ ⟨hp i,by simp [b,hact,pivotGap,a]⟩,
      by unfold m v z at hm0; simp [b,hact,hm0,pivotFactor]⟩
  obtain ⟨hkx,hky,hdx,hdy,hd,hg,⟨u,hu,hsum⟩,hmax⟩ := hdata
  have hineq := hn m b x y hm'.2.1 hbτ.2.1 hx'.2.1 (hy'.trans hyτ.2.1)
    hbR hT hclear hkx hky hdx hdy hd hg u hu hsum
  let W := ∑ i ∈ Finset.range n, charge z.2.1 z.2.2 (a.obs i w) m b
  have hW : A*(N*(m-b))^2 ≤ W := by
    rw [mul_pow,show N^2 = (n:ℝ) from sq_sqrt (by positivity),← mul_assoc]
    exact hs m b hm'.2.2 hbτ.2.2
  have hcost' : c*W ≤ cost z.2.2 Z (N • y) - cost z.2.2 Z (N • x) +
      e*(‖N • x‖^2 + ‖N • y‖^2) + e := by
    have hsc (v : V) : ‖N • v‖^2 = (n:ℝ)*‖v‖^2 := by
      rw [norm_smul,Real.norm_eq_abs,abs_of_pos hnp,mul_pow,show N^2 = (n:ℝ) from sq_sqrt (by positivity)]
    rw [hsc,hsc,← mul_add]
    unfold cost
    rw [← htZ]
    dsimp only at hineq
    exact (le_add_of_nonneg_left (sub_nonneg.mpr hmax)).trans
      (hineq.trans (add_le_add le_rfl (hbk.trans (half_le_self he0.le))))
  obtain ⟨hne,hsmall⟩ := hcost Z _ U _ W _ hZ hY hU hTY hX hW hcost'
  unfold F
  rw [Prod.mk_sub_mk,Prod.norm_def,max_lt_iff,Real.norm_eq_abs,← hbe]
  refine ⟨?_,hne⟩
  change |criticalRate n * m - criticalRate n * b| < α
  rw [← mul_sub]
  exact lt_of_not_ge fun hfar' ↦ (not_le.mpr hsmall) (hfar m hfar')

theorem held_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hl : f.loc = false) (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d false q Q n w))
      atTop (fun z : ℝ × V ↦ (if f.active then z.1 else 0, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) :=
  (held_limit_and_score s d f hq ht hr hl hm hfit).1

/-- All subsets, in either orientation. The endpoint coordinate vanishes
when its three determining parameters are held. The other coordinates
are root-n log scale, critical shape and opposite shape errors. -/
theorem regime_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hfit : MultiFit s hq d f Q) :
    TendstoInDistribution (fun n w ↦ (displacement d q Q n w, multiError d false q Q n w))
      atTop (fun z : ℝ × V ↦ (if f.active then z.1 else 0, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  cases hl : f.loc with
  | false => exact held_limit s d f hq ht hr hl hm hfit
  | true => simpa only [Free.active,hl,Bool.true_or,ite_true,Bool.not_true] using
      (global_limit s d f hq ht hr hl hm hfit)

/-- A measurable strongly consistent global selection for each free subset. -/
theorem exists_regime_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2)) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ multiRegion d f q ∧
        IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w)
          (domain ∩ multiRegion d f q) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun n w ↦
        (displacement d q M.estimate n w, multiError d false q M.estimate n w)) atTop
      (fun z : ℝ × V ↦ (if f.active then z.1 else 0, project hr f z.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  obtain ⟨M,hM⟩ := Strong.selection hq (FKMLRegular.observed s hq)
    (multiRegion_closed d f q) (multiRegion_self d f q)
  refine ⟨M, hM, regime_limit s d f hq ht hr
    (fun n ↦ (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLCritical
