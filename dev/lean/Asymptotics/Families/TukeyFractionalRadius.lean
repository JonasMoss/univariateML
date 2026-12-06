module

public import Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular

noncomputable def fractionalRadiusParam (l r : ℝ) : V := WithLp.toLp 2 ![1,l*r,l]

theorem fractionalRadius_cap {l r : ℝ} (hl : 0<l) (h1 : l<1) (hr : 0<r) :
    fractionalRadiusParam l r∈boundedCap l := ⟨⟨mul_pos hl hr,h1.le⟩,le_rfl⟩

theorem fractionalRadius_image {l r : ℝ} (hl : 0<l) (hr : 0<r) :
    physical (fractionalRadiusParam l r) '' Ioo 0 1=Ioo (1-r) (1+r) := by
  rw [physical_image_positive (p:=fractionalRadiusParam l r) (mul_pos hl hr) hl]
  change Ioo (1-l*r/l) (1+l*r/l)=_
  rw [show l*r/l=r by field_simp]

theorem fractionalRadius_density {l r x : ℝ} (hl : 0<l) (h1 : l<1) (hr : 0<r)
    (hx : |x-1|<r) :
    density x (fractionalRadiusParam l r)=density (1+(x-1)/r) (subuniformParam l)/r := by
  have hy : 1+(x-1)/r∈Ioo (0:ℝ) 2 := by
    have ha := abs_lt.mp hx
    constructor
    · have h := (lt_div_iff₀ hr).2 (show -1*r<x-1 by linarith [ha.1])
      linarith
    · have h := (div_lt_iff₀ hr).2 (show x-1<1*r by linarith [ha.2])
      linarith
  obtain ⟨u,hu,he⟩ := (show 1+(x-1)/r∈physical (subuniformParam l) '' Ioo 0 1 by
    rwa [subuniformParam_image hl])
  have hpx : physical (fractionalRadiusParam l r) u=x := by
    change 1+l*r*UnivariateML.TLHeldScale.Q l u=x
    change 1+l*UnivariateML.TLHeldScale.Q l u=1+(x-1)/r at he
    have h := congrArg (fun z : ℝ ↦ (z-1)*r) he
    change (1+l*UnivariateML.TLHeldScale.Q l u-1)*r=(1+(x-1)/r-1)*r at h
    field_simp [hr.ne'] at h
    nlinarith only [h]
  nth_rw 1 [←hpx]
  rw [density_on_graph_wide (fractionalRadius_cap hl h1 hr).1 hu,←he,
    density_on_graph_wide (subuniformParam_cap hl h1).1 hu]
  change UnivariateML.LocScaleTukeyLambda.weight l u / (l*r) = UnivariateML.LocScaleTukeyLambda.weight l u / l / r
  ring

theorem fractionalRadius_pos {l r x : ℝ} (hl : 0<l) (h1 : l<1) (hr : 0<r) (hx : |x-1|<r) :
    0<density x (fractionalRadiusParam l r) := by
  have h : x∈physical (fractionalRadiusParam l r) '' Ioo 0 1 := by
    rw [fractionalRadius_image hl hr]
    exact ⟨by linarith [(abs_lt.mp hx).1],by linarith [(abs_lt.mp hx).2]⟩
  obtain ⟨u,hu,rfl⟩ := h
  exact density_graph_pos (show fractionalRadiusParam l r∈fitDomain from ⟨mul_pos hl hr,⟨show -1≤l by linarith,h1.le⟩⟩) hu

noncomputable def fractionalRadiusScore (l : ℝ) (hl : 0<l) (r x : ℝ) :=
  -1+(|x-1|/r)*subuniformPhysicalScore l hl (1-|x-1|/r)

/-- Log-radius score from the exact scale identity. -/
theorem fractionalRadiusLog_deriv {l r x : ℝ} (hl : 0<l) (h1 : l<1) (hr : 0<r)
    (hx : |x-1|<r) :
    HasDerivAt (fun v ↦ log (density x (fractionalRadiusParam l v)))
      (fractionalRadiusScore l hl r x/r) r := by
  let d := |x-1|
  have hy : 1-d/r∈Ioo (0:ℝ) 2 := by
    have hd : 0≤d := abs_nonneg _
    have h : d/r<1 := (div_lt_one hr).2 hx
    have h' : 0≤d/r := div_nonneg hd hr.le
    exact ⟨by linarith,by linarith⟩
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hy
  have hlog := subuniformObsScore_deriv hl h1 hu
  rw [he] at hlog
  have hpath : HasDerivAt (fun v : ℝ ↦ 1-d/v) (d/r^2) r := by
    convert (hasDerivAt_const r (1:ℝ)).sub ((hasDerivAt_const r d).div (hasDerivAt_id r) hr.ne') using 1
    · funext v; rfl
    · simp
      ring
  have H := (hlog.comp r hpath).sub ((hasDerivAt_id r).log hr.ne')
  have hder : HasDerivAt (fun v ↦ log (density (1-d/v) (subuniformParam l))-log v)
      (fractionalRadiusScore l hl r x/r) r := by
    convert H using 1
    · funext v; rfl
    · unfold fractionalRadiusScore
      change (-1+(d/r)*subuniformPhysicalScore l hl (1-d/r))/r=_
      rw [show subuniformPhysicalScore l hl (1-d/r)=subuniformObsScore l (clampedCDF hl ((1-d/r-1)/l)) by rfl]
      simp only [id_eq]
      field_simp [hr.ne']
      ring
  apply hder.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hr,Ioi_mem_nhds hx] with v hv hv'
  rw [fractionalRadius_density hl h1 hv hv']
  have hd : density (1+(x-1)/v) (subuniformParam l)=density (1-d/v) (subuniformParam l) := by
    by_cases h : 0≤x-1
    · have he' : 1-d/v=2-(1+(x-1)/v) := by dsimp [d]; rw [abs_of_nonneg h]; ring
      rw [he',subuniform_density_reflect hl h1]
    · have he' : 1-d/v=1+(x-1)/v := by dsimp [d]; rw [abs_of_neg (lt_of_not_ge h)]; ring
      rw [he']
  rw [hd,log_div _ hv.ne']
  have hh : 1-d/v∈Ioo (0:ℝ) 2 := by
    have h := (div_lt_one hv).2 hv'
    have h' : 0≤d/v := div_nonneg (abs_nonneg _) hv.le
    exact ⟨by linarith,by linarith⟩
  obtain ⟨u,hu,he⟩ := (show 1-d/v∈physical (subuniformParam l) '' Ioo 0 1 by rwa [subuniformParam_image hl])
  rw [←he]
  exact (density_graph_pos (show subuniformParam l∈fitDomain from ⟨hl,⟨show -1≤l by linarith,h1.le⟩⟩) hu).ne'

theorem fractionalRadiusScore_strictAnti {l x : ℝ} (hl : 0<l) (h1 : l<1) (hx : x≠1) :
    StrictAntiOn (fun r ↦ fractionalRadiusScore l hl r x) (Ioi |x-1|) := by
  intro r hr t ht hrt
  have hd : 0 < |x-1| := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hr0 : 0<r := hd.trans hr
  have ht0 : 0<t := hd.trans ht
  have hdiv : |x-1|/t < |x-1|/r := div_lt_div_of_pos_left hd hr0 hrt
  have hR : 1-|x-1|/r∈Ioo (0:ℝ) 2 := ⟨by linarith [(div_lt_one hr0).2 hr],
    by linarith [div_nonneg hd.le hr0.le]⟩
  have hT : 1-|x-1|/t∈Ioo (0:ℝ) 2 := ⟨by linarith [(div_lt_one ht0).2 ht],
    by linarith [div_nonneg hd.le ht0.le]⟩
  have hs := subuniformPhysicalScore_strictAnti hl h1 hR hT (by linarith)
  have hp : 0<subuniformPhysicalScore l hl (1-|x-1|/t) := by
    rw [←subuniformPhysicalScore_midpoint hl]
    exact subuniformPhysicalScore_strictAnti hl h1 hT (by norm_num) (by linarith [div_pos hd ht0])
  unfold fractionalRadiusScore
  have h := mul_lt_mul hdiv hs.le hp (div_nonneg hd.le hr0.le)
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def FractionalRadiusFits {l : ℝ} (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) : Prop :=
    ∀ n>0,∀ᵐ ω ∂P,0<m.estimate n ω ∧ ∀ r>0,
      (∏ i : Fin n,density (s.obs i ω) (fractionalRadiusParam l r))≤
      ∏ i : Fin n,density (s.obs i ω) (fractionalRadiusParam l (m.estimate n ω))

theorem fractionalRadius_fit_root {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalRadiusFits s m) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n,|s.obs i ω-1|<m.estimate n ω) ∧
      (∑ i : Fin n,fractionalRadiusScore l hl (m.estimate n ω) (s.obs i ω))=0 := by
  have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 2 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioo.mem).mpr (subuniform_support hl h1)
  filter_upwards [hm n hn,hs] with ω hfit hw
  let b := m.estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hb : 0<b := hfit.1
  have hpos (r : ℝ) (hr : 0<r) (i : Fin n) (hi : |x i-1|<r) : 0<density (x i) (fractionalRadiusParam l r) :=
    fractionalRadius_pos hl h1 hr hi
  have htruth : 0<∏ i : Fin n,density (x i) (fractionalRadiusParam l 1) :=
    Finset.prod_pos fun i _ ↦ hpos 1 one_pos i (abs_lt.mpr ⟨by linarith [(hw i).1],by linarith [(hw i).2]⟩)
  have hB : 0<∏ i : Fin n,density (x i) (fractionalRadiusParam l b) :=
    htruth.trans_le (hfit.2 1 one_pos)
  have hfeas (i : Fin n) : |x i-1|<b := by
    by_contra! hi
    have hzero : density (x i) (fractionalRadiusParam l b)=0 := by
      apply boundedCap_density_off_image h1 (fractionalRadius_cap hl h1 hb)
      rw [fractionalRadius_image hl hb]
      intro h
      have ht : |x i-1|<b := abs_lt.mpr ⟨by linarith [h.1],by linarith [h.2]⟩
      exact hi.not_gt ht
    exact hB.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hzero)
  let L (r : ℝ) := ∑ i : Fin n,log (density (x i) (fractionalRadiusParam l r))
  have hder : HasDerivAt L (∑ i : Fin n,fractionalRadiusScore l hl b (x i)/b) b :=
    HasDerivAt.fun_sum fun i _ ↦ fractionalRadiusLog_deriv hl h1 hb (hfeas i)
  have hmax : IsLocalMax L b := by
    have hball : ∀ᶠ r in 𝓝 b,∀ i : Fin n,|x i-1|<r := by
      exact eventually_all.mpr fun i ↦ Ioi_mem_nhds (hfeas i)
    filter_upwards [hball,Ioi_mem_nhds hb] with r hr hr0
    unfold L
    rw [←log_prod (fun i _ ↦ (hpos r hr0 i (hr i)).ne'),←log_prod (fun i _ ↦ (hpos b hb i (hfeas i)).ne')]
    exact Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos r hr0 i (hr i)) (hfit.2 r hr0)
  have hz := hmax.hasDerivAt_eq_zero hder
  rw [←Finset.sum_div,div_eq_zero_iff] at hz
  exact ⟨hfeas,hz.resolve_right hb.ne'⟩

theorem fractionalRadius_root_crossing {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalRadiusFits s m) {n : ℕ} (hn : 0<n) (a : ℝ) :
    ∀ᵐ ω ∂P, a<m.estimate n ω ↔
      (¬∀ i : Fin n,|s.obs i ω-1|<a) ∨ 0<∑ i : Fin n,fractionalRadiusScore l hl a (s.obs i ω) := by
  have hnull : (law (subuniformParam l)) {1}=0 := by
    rw [law,withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hnoc : ∀ᵐ ω ∂P,∀ i,s.obs i ω≠1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x≠(1:ℝ)) (measurableSet_singleton _).compl.mem).mpr
    exact ae_iff.mpr (by simpa using hnull)
  filter_upwards [fractionalRadius_fit_root hl h1 s m hm hn,hnoc] with ω hroot hw
  let F : Set ℝ := {r | ∀ i : Fin n,|s.obs i ω-1|<r}
  let S (r : ℝ) := ∑ i : Fin n,fractionalRadiusScore l hl r (s.obs i ω)
  have hanti : StrictAntiOn S F := by
    intro r hr t ht hrt
    unfold S
    apply Finset.sum_lt_sum
    · intro i _
      exact ((fractionalRadiusScore_strictAnti hl h1 (hw i)) (hr i) (ht i) hrt).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,fractionalRadiusScore_strictAnti hl h1 (hw 0) (hr ⟨0,hn⟩) (ht ⟨0,hn⟩) hrt⟩
  exact Monotone.root_tail (T:=univ) (F:=F) (score:=S)
    (fun r hr t _ hrt i ↦ (hr i).trans_le hrt) hanti hroot.1 hroot.2 (mem_univ a)

end Asymptotics.TukeyLambdaRegular
end
