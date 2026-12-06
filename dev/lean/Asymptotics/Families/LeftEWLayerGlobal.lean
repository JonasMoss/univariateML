module
public import Asymptotics.Families.LeftEWLayerWindowFit
public import Asymptotics.Families.Twopiece4GedGlobalPoisson

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEWLayerGlobal
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.EW
open LeftEWLayerProcess LeftEWLayerLaw LeftEWLayerWindow LeftEWLayerCondition LeftEWLayerWindowFit
open LeftEWLayerPerturb LeftEWLayerEnvelope LeftLayerRace
open Twopiece4GedPathLaw Twopiece4GedRaceConvergence Twopiece4UniformSoftmin Twopiece4GedGlobalPoisson
open scoped LeftEWLayerWindow

def domain : Set (ℝ×ℝ) := insert (0,0) (Ioi 0 ×ˢ (univ:Set ℝ))

noncomputable def criterion (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  if p=(0,0) then 0 else limitGain x p

theorem loss_half {u : ℝ} (hu : 0<u) : u/2<loss u := by
  change u/2<ew_loss u
  unfold ew_loss ew_err
  rw [max_eq_left hu.le,ite_eq_left hu]
  linarith [PowerLayerContactClearance.ew_error_lower hu]

theorem gain_nonneg_width {x : ℕ→ℝ} {p : ℝ×ℝ} (hell : 0<p.1)
    (hg : 0≤limitGain x p) : 1<p.1 ∧ 0<p.2 ∧ p.2≤4*p.1 := by
  have htail : 0≤transformedLimit loss x p := tsum_nonneg fun i ↦
    loss_nonneg (mul_nonneg (exp_pos _).le (heat_nonneg _ _))
  have hL := loss_half (exp_pos p.2)
  have h : exp p.2/2<p.1*p.2 := by unfold limitGain at hg; linarith
  have hz : 0<p.2 := pos_of_mul_pos_right ((half_pos (exp_pos _)).trans h) hell.le
  have hw : 1<p.1 := by
    by_contra! H
    have hh := mul_le_mul_of_nonneg_right H hz.le
    linarith [PowerLayerContactClearance.exp_half_gt p.2]
  have hZ : p.2≤4*p.1 := by
    have H := pow_div_factorial_le_exp p.2 hz.le 2
    norm_num at H
    apply le_of_lt
    by_contra! hh
    have hd := mul_le_mul_of_nonneg_right hh hz.le
    nlinarith only [H,h,hd]
  exact ⟨hw,hz,hZ⟩

theorem tail_lower {x : ℕ→ℝ} (hx : x∈good) {p : ℝ×ℝ} (hell : 0<p.1) :
    exp p.2/2*(1+limitTail x p.1)≤loss (exp p.2)+transformedLimit loss x p := by
  have hs : Summable (fun i ↦ exp p.2/2*heat (gap x i) p.1) := by
    have h := (gap_summable x hx.1 hx.2 hell).mul_left (exp p.2/2)
    simpa only [heat,ite_eq_right hell.ne'] using h
  have hs' : Summable (fun i ↦ loss (exp p.2*heat (gap x i) p.1)) := by
    apply Summable.of_norm_bounded (g:=fun i ↦ exp p.2*exp (-gap x i/p.1))
      ((gap_summable x hx.1 hx.2 hell).mul_left _)
    intro i
    exact (loss_norm _ (mul_nonneg (exp_pos _).le (heat_nonneg _ _))).trans_eq (by simp [heat,hell.ne',exp_pos])
  have H := hs.tsum_le_tsum (fun i ↦ by
    have h := loss_half (mul_pos (exp_pos p.2) (show 0<heat (gap x i) p.1 by simp [heat,hell.ne',exp_pos]))
    linarith) hs'
  rw [tsum_mul_left] at H
  unfold limitTail transformedLimit
  linarith [loss_half (exp_pos p.2)]

theorem shot_lower_raw {x : ℕ→ℝ} (hx : x∈good)
    (havg : Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ ell : ℝ in atTop,3/4*ell≤1+limitTail x ell := by
  have h := shot_lower hx.2 (show 0<(headTail x).2.2 from hx.1 1) havg
  filter_upwards [h,eventually_gt_atTop (0:ℝ)] with ell h1 hell
  have he : tail (fun i ↦ (headTail x).2.1+(headTail x).2.2+offset (headTail x).1 i)
      (headTail x).2.1 ell=limitTail x ell := by
    unfold tail limitTail
    simp only [heat,ite_eq_right hell.ne']
    apply tsum_congr
    intro i
    rw [gap_eq x hx.1]
    congr 1
    dsimp [headTail]
    ring
  rwa [← he]

theorem large_width_loses {x : ℕ→ℝ} (hx : x∈good)
    (havg : Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ ell : ℝ in atTop,∀ z : ℝ,limitGain x (ell,z)<0 := by
  filter_upwards [shot_lower_raw hx havg,eventually_gt_atTop (0:ℝ)] with ell hcount hell z
  have hL := tail_lower (p:=(ell,z)) hx hell
  have hB := mul_le_mul_of_nonneg_left hcount (half_pos (exp_pos z)).le
  have hE : exp 1*z≤exp z := by
    have H := mul_le_mul_of_nonneg_left (add_one_le_exp (z-1)) (exp_pos 1).le
    rw [mul_add,mul_one,← exp_add,show 1+(z-1)=z by ring] at H
    linarith
  have hEuler : (8/3:ℝ)<exp 1 := (by norm_num : (8/3:ℝ)<2.7182818283).trans exp_one_gt_d9
  have hstrict : ell*z<exp z/2*(1+limitTail x ell) := by
    by_cases hz : 0<z
    · have H := mul_lt_mul_of_pos_right hEuler (mul_pos hell hz)
      have H' := mul_le_mul_of_nonneg_left hE hell.le
      nlinarith only [H,H',hB]
    · have H := mul_nonpos_of_nonneg_of_nonpos hell.le (le_of_not_gt hz)
      have ht : 0≤limitTail x ell := tsum_nonneg fun i ↦ heat_nonneg _ _
      have Hp := mul_pos (half_pos (exp_pos z)) (by linarith : 0<1+limitTail x ell)
      linarith
  unfold limitGain
  linarith only [hL,hstrict]

theorem average_ae : ∀ᵐ x ∂stdExpSpace,
    Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1) := by
  apply ae_of_ae_map (f:=headTail) (μ:=stdExpSpace) (p:=fun z ↦ Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1)) headTail_measurable.aemeasurable
  rw [headTail_law]
  exact poisson_good.mono fun z hz ↦ hz.2.2

noncomputable def radius (R : ℝ) := max 1 R

theorem radius_pos (R : ℝ) : 0<radius R := one_pos.trans_le (le_max_left _ _)
theorem radius_ge (R : ℝ) : R≤radius R := le_max_right _ _
theorem radius_half (R : ℝ) : (1/2:ℝ)≤radius R := (by norm_num : (1/2:ℝ)≤1).trans (le_max_left _ _)

noncomputable def win (R : ℝ) (x : ℕ→ℝ) :=
  LeftEWLayerWindowFit.windowStat (d:=1/2) (R:=radius R) (S:=8*radius R)
    (by norm_num) (radius_pos R) (mul_nonneg (by norm_num) (radius_pos R).le) x

theorem win_meas (R : ℝ) : Measurable (win R) :=
  windowStat_meas (by norm_num) (radius_pos R) (mul_nonneg (by norm_num) (radius_pos R).le)

local notation "U" R => ClosedWindow (1/2:ℝ) (radius R) (8*radius R)

noncomputable def winPath (R : ℝ) (x : ℕ→ℝ) : C(U R,ℝ) :=
  closePath (limitPath (1/2) (radius R) (8*radius R) (by norm_num) (radius_pos R)
    (mul_nonneg (by norm_num) (radius_pos R).le) x)

theorem winPath_eval {x : ℕ→ℝ} (hx : x∈good) (R : ℝ) (p : U R) :
    winPath R x p=criterion x (coords p) := by
  rcases p with u|p
  · simp [winPath,closePath,coords,criterion]
  · have h : ((p.1:ℝ),(p.2:ℝ))≠((0:ℝ),(0:ℝ)) := fun h ↦
      (show 0<(p.1:ℝ) from (by norm_num : 0<(1/2:ℝ)).trans_le p.1.prop.1).ne' (congrArg Prod.fst h)
    simp [winPath,closePath,limitPath,hx,criterion,coords,h]

theorem coords_domain (R : ℝ) (p : U R) : coords p∈domain := by
  rcases p with u|p
  · exact mem_insert _ _
  · exact mem_insert_of_mem _ ⟨(by norm_num : 0<(1/2:ℝ)).trans_le p.1.prop.1,mem_univ _⟩

theorem nonnegative_mem {x : ℕ→ℝ} {B R : ℝ} (hB : ∀ ell≥B,∀ z,limitGain x (ell,z)<0)
    (hR : B≤radius R) {p : ℝ×ℝ} (hp : p∈domain) (hv : 0≤criterion x p) :
    ∃ u : U R,coords u=p := by
  rcases mem_insert_iff.mp hp with rfl|hp
  · exact ⟨Sum.inl (),rfl⟩
  · have hp1 : 0<p.1 := hp.1
    have hne : p≠(0,0) := fun h ↦ hp1.ne' (congrArg Prod.fst h)
    rw [criterion,ite_eq_right hne] at hv
    obtain ⟨hw,hz,hZ⟩ := gain_nonneg_width hp1 hv
    have hlt : p.1<radius R := by
      by_contra! h
      exact (hB p.1 (hR.trans h) p.2).not_ge hv
    exact ⟨Sum.inr (⟨p.1,(by norm_num : (1/2:ℝ)≤1).trans hw.le,hlt.le⟩,
      ⟨p.2,hz.le,by linarith [radius_pos R]⟩),rfl⟩

theorem win_global {x : ℕ→ℝ} (hx : x∈good) {B R : ℝ}
    (hB : ∀ ell≥B,∀ z,limitGain x (ell,z)<0) (hR : B≤radius R) :
    win R x∈domain ∧ IsMaxOn (criterion x) domain (win R x) := by
  let t := selector (1/2) (radius R) (8*radius R) (winPath R x)
  have he : win R x=coords t := rfl
  have hmax := selector_max (winPath R x)
  have hnonneg : 0≤criterion x (coords t) := by
    have H := hmax (mem_univ (Sum.inl ()))
    change winPath R x (Sum.inl ())≤winPath R x t at H
    rw [winPath_eval hx,winPath_eval hx] at H
    simpa [coords,criterion] using H
  refine ⟨he ▸ coords_domain R t,?_⟩
  rw [he]
  intro p hp
  by_cases hp' : 0≤criterion x p
  · obtain ⟨u,hu⟩ := nonnegative_mem hB hR hp hp'
    have H := hmax (mem_univ u)
    change winPath R x u≤winPath R x t at H
    rwa [winPath_eval hx,winPath_eval hx,hu] at H
  · exact (le_of_not_ge hp').trans hnonneg

theorem global_unique_ae : ∀ᵐ x ∂stdExpSpace,∃ t∈domain,IsMaxOn (criterion x) domain t ∧
    ∀ u∈domain,IsMaxOn (criterion x) domain u→u=t := by
  have hU : ∀ᵐ x ∂stdExpSpace,∀ k : ℕ,∀ p q : U (k:ℝ),
      IsMaxOn (winPath (k:ℝ) x) univ p → IsMaxOn (winPath (k:ℝ) x) univ q → p=q := by
    apply ae_all_iff.2
    intro k
    exact closePath_unique (by norm_num) (radius_pos k) (mul_nonneg (by norm_num) (radius_pos k).le)
  filter_upwards [good_ae,average_ae,hU] with x hx havg hu
  obtain ⟨B,hB⟩ := eventually_atTop.mp (large_width_loses hx havg)
  obtain ⟨k,hk⟩ := exists_nat_gt B
  have hR : B≤radius (k:ℝ) := hk.le.trans (radius_ge _)
  have h := win_global hx hB hR
  refine ⟨win (k:ℝ) x,h.1,h.2,fun u hu0 hmax ↦ ?_⟩
  have hnonneg : 0≤criterion x u := by
    have H := hmax (mem_insert (0,0) _)
    change criterion x (0,0)≤criterion x u at H
    simpa [criterion] using H
  obtain ⟨p,hp⟩ := nonnegative_mem hB hR hu0 hnonneg
  let q := selector (1/2) (radius (k:ℝ)) (8*radius (k:ℝ)) (winPath (k:ℝ) x)
  have hq : win (k:ℝ) x=coords q := rfl
  have hm : IsMaxOn (winPath (k:ℝ) x) univ p := by
    intro v _
    change winPath (k:ℝ) x v≤winPath (k:ℝ) x p
    rw [winPath_eval hx,winPath_eval hx,hp]
    exact hmax (coords_domain _ v)
  rw [hq,← hp,hu k p q hm (selector_max _)]

noncomputable def globalStat (x : ℕ→ℝ) : ℝ×ℝ := by
  classical
  exact if h : ∃ t∈domain,IsMaxOn (criterion x) domain t then h.choose else (0,0)

theorem win_eventually : ∀ᵐ x ∂stdExpSpace,∀ᶠ R : ℝ in atTop,win R x=globalStat x := by
  filter_upwards [good_ae,average_ae,global_unique_ae] with x hx havg hg
  obtain ⟨t,ht,hm,hu⟩ := hg
  have he : globalStat x=t := by
    have h : ∃ t∈domain,IsMaxOn (criterion x) domain t := ⟨t,ht,hm⟩
    unfold globalStat
    rw [dite_eq_left h]
    exact hu _ h.choose_spec.1 h.choose_spec.2
  obtain ⟨B,hB⟩ := eventually_atTop.mp (large_width_loses hx havg)
  filter_upwards [eventually_ge_atTop B] with R hR
  rw [he]
  have H := win_global hx hB (hR.trans (radius_ge _))
  exact hu _ H.1 H.2

theorem globalStat_meas : AEMeasurable globalStat stdExpSpace := by
  apply aemeasurable_of_tendsto_metrizable_ae atTop (fun R ↦ (win_meas R).aemeasurable)
  filter_upwards [win_eventually] with x hx
  exact tendsto_const_nhds.congr' (hx.mono fun _ h ↦ h.symm)

#print axioms global_unique_ae
#print axioms win_eventually
#print axioms large_width_loses
end Asymptotics.LeftEWLayerGlobal
