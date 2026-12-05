module
public import Asymptotics.Families.TukeyFractionalRadiusTransfer
public import Asymptotics.Families.TukeyFractionalMarked
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular

noncomputable def fractionalLocationParam (l t : ℝ) : V := WithLp.toLp 2 ![1+t,l,l]

theorem fractionalLocation_cap {l : ℝ} (hl : 0<l) (h1 : l<1) (t : ℝ) :
    fractionalLocationParam l t∈boundedCap l := ⟨⟨hl,h1.le⟩,le_rfl⟩

theorem fractionalLocation_image {l : ℝ} (hl : 0<l) (t : ℝ) :
    physical (fractionalLocationParam l t) '' Ioo 0 1=Ioo t (2+t) := by
  rw [physical_image_positive (p:=fractionalLocationParam l t) hl hl]
  change Ioo (1+t-l/l) (1+t+l/l)=_
  rw [div_self hl.ne']
  ring_nf

theorem fractionalLocation_density {l t x : ℝ} (hl : 0<l) (h1 : l<1) (hx : x∈Ioo t (2+t)) :
    density x (fractionalLocationParam l t)=density (x-t) (subuniformParam l) := by
  obtain ⟨u,hu,hq⟩ := (show x∈physical (fractionalLocationParam l t) '' Ioo 0 1 by rwa [fractionalLocation_image hl])
  have he : physical (subuniformParam l) u=x-t := by
    change 1+t+l*UnivariateML.TLHeldScale.Q l u=x at hq
    change 1+l*UnivariateML.TLHeldScale.Q l u=x-t
    linarith only [hq]
  nth_rw 1 [←hq]
  rw [density_on_graph_wide (fractionalLocation_cap hl h1 t).1 hu,←he,
    density_on_graph_wide (subuniformParam_cap hl h1).1 hu]
  rfl

theorem fractionalLocation_pos {l t x : ℝ} (hl : 0<l) (h1 : l<1) (hx : x∈Ioo t (2+t)) :
    0<density x (fractionalLocationParam l t) := by
  obtain ⟨u,hu,hq⟩ := (show x∈physical (fractionalLocationParam l t) '' Ioo 0 1 by rwa [fractionalLocation_image hl])
  rw [←hq]
  exact density_graph_pos (show fractionalLocationParam l t∈fitDomain from ⟨hl,⟨show -1≤l by linarith,h1.le⟩⟩) hu

noncomputable def fractionalLocScore (l : ℝ) (hl : 0<l) (x : ℝ) :=
  -subuniformPhysicalScore l hl x

theorem fractionalLocScore_deriv {l t x : ℝ} (hl : 0<l) (h1 : l<1) (hx : x∈Ioo t (2+t)) :
    HasDerivAt (fun t ↦ log (density x (fractionalLocationParam l t))) (fractionalLocScore l hl (x-t)) t := by
  have hy : x-t∈Ioo 0 2 := ⟨by linarith [hx.1],by linarith [hx.2]⟩
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hl hy
  have h := subuniformObsScore_deriv hl h1 hu
  rw [he] at h
  have h' := h.comp t ((hasDerivAt_id t).const_sub x)
  have hder : HasDerivAt (fun u ↦ log (density (x-u) (subuniformParam l))) (fractionalLocScore l hl (x-t)) t := by
    convert h' using 1
    · rfl
    · unfold fractionalLocScore subuniformPhysicalScore
      ring
  apply hder.congr_of_eventuallyEq
  filter_upwards [Iio_mem_nhds hx.1,Ioi_mem_nhds (show x-2<t by linarith [hx.2])] with u hu hu'
  rw [fractionalLocation_density hl h1 ⟨hu,by linarith only [show x-2<u from hu']⟩]

theorem fractionalLocScore_antitone {l : ℝ} (hl : 0<l) (h1 : l<1) (x : ℝ) :
    StrictAntiOn (fun t ↦ fractionalLocScore l hl (x-t)) (Ioo (x-2) x) := by
  intro t ht u hu htu
  unfold fractionalLocScore
  apply neg_lt_neg
  exact subuniformPhysicalScore_strictAnti hl h1
    ⟨by linarith [hu.2],by linarith [hu.1]⟩
    ⟨by linarith [ht.2],by linarith [ht.1]⟩ (by linarith)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def FractionalLocationFits {l : ℝ} (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) : Prop :=
    ∀ n>0,∀ᵐ ω ∂P,∀ t : ℝ,
      (∏ i : Fin n,density (s.obs i ω) (fractionalLocationParam l t))≤
      ∏ i : Fin n,density (s.obs i ω) (fractionalLocationParam l (m.estimate n ω))

theorem fractionalLocation_fit_root {l : ℝ} (hl : 0<l) (h1 : l<1) (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalLocationFits s m) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n,s.obs i ω∈Ioo (m.estimate n ω) (2+m.estimate n ω)) ∧
      (∑ i : Fin n,fractionalLocScore l hl (s.obs i ω-m.estimate n ω))=0 := by
  have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 2 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioo.mem).mpr (subuniform_support hl h1)
  filter_upwards [hm n hn,hs] with ω hfit hw
  let b := m.estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hpos (t : ℝ) (i : Fin n) (hi : x i∈Ioo t (2+t)) : 0<density (x i) (fractionalLocationParam l t) := by
    exact fractionalLocation_pos hl h1 hi
  have htruth : 0<∏ i : Fin n,density (x i) (fractionalLocationParam l 0) :=
    Finset.prod_pos fun i _ ↦ hpos 0 i (by simpa using hw i)
  have hB : 0<∏ i : Fin n,density (x i) (fractionalLocationParam l b) := htruth.trans_le (hfit 0)
  have hfeas (i : Fin n) : x i∈Ioo b (2+b) := by
    by_contra hi
    have hz : density (x i) (fractionalLocationParam l b)=0 :=
      boundedCap_density_off_image h1 (fractionalLocation_cap hl h1 b)
        (by rwa [fractionalLocation_image hl])
    exact hB.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  let L (t : ℝ) := ∑ i : Fin n,log (density (x i) (fractionalLocationParam l t))
  have hder : HasDerivAt L (∑ i : Fin n,fractionalLocScore l hl (x i-b)) b :=
    HasDerivAt.fun_sum fun i _ ↦ fractionalLocScore_deriv hl h1 (hfeas i)
  have hmax : IsLocalMax L b := by
    have hball : ∀ᶠ t in 𝓝 b,∀ i : Fin n,x i∈Ioo t (2+t) := by
      apply eventually_all.mpr
      intro i
      filter_upwards [Iio_mem_nhds (hfeas i).1,Ioi_mem_nhds (show x i-2<b by linarith [(hfeas i).2])] with t ht hu
      exact ⟨ht,by linarith only [show x i-2<t from hu]⟩
    filter_upwards [hball] with t ht
    unfold L
    rw [←log_prod (fun i _ ↦ (hpos t i (ht i)).ne'),←log_prod (fun i _ ↦ (hpos b i (hfeas i)).ne')]
    exact Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos t i (ht i)) (hfit t)
  exact ⟨hfeas,hmax.hasDerivAt_eq_zero hder⟩

theorem fractionalLocation_root_crossing {l : ℝ} (hl : 0<l) (h1 : l<1) (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalLocationFits s m) {n : ℕ} (hn : 0<n) (t : ℝ) :
    ∀ᵐ ω ∂P, t<m.estimate n ω ↔
      (∃ i : Fin n,2+t≤s.obs i ω) ∨
      ((∀ i : Fin n,s.obs i ω∈Ioo t (2+t)) ∧ 0<∑ i : Fin n,fractionalLocScore l hl (s.obs i ω-t)) := by
  filter_upwards [fractionalLocation_fit_root hl h1 s m hm hn] with ω hroot
  let F : Set ℝ := {t | ∀ i : Fin n,s.obs i ω∈Ioo t (2+t)}
  let S (t : ℝ) := ∑ i : Fin n,fractionalLocScore l hl (s.obs i ω-t)
  have hanti : StrictAntiOn S F := by
    intro a ha b hb hab
    unfold S
    have hh (i : Fin n) : fractionalLocScore l hl (s.obs i ω-b)<fractionalLocScore l hl (s.obs i ω-a) :=
      fractionalLocScore_antitone hl h1 (s.obs i ω) ⟨by linarith [(ha i).2],(ha i).1⟩
        ⟨by linarith [(hb i).2],(hb i).1⟩ hab
    exact Finset.sum_lt_sum (fun i _ ↦ (hh i).le) ⟨⟨0,hn⟩,Finset.mem_univ _,hh _⟩
  by_cases hleft : ∃ i : Fin n,2+t≤s.obs i ω
  · obtain ⟨i,hi⟩ := hleft
    have ht : t<m.estimate n ω := by linarith [(hroot.1 i).2]
    exact iff_of_true ht (Or.inl ⟨i,hi⟩)
  · by_cases ht : t∈F
    · refine ⟨fun h ↦ Or.inr ⟨ht,?_⟩,?_⟩
      · have hh := hanti ht hroot.1 h
        simpa [S,hroot.2] using hh
      · rintro (h|⟨_,hs⟩)
        · exact (hleft h).elim
        · by_contra! hh
          rcases hh.eq_or_lt with he|he
          · rw [←he,hroot.2] at hs
            exact lt_irrefl _ hs
          · have h := hanti hroot.1 ht he
            change S t< S (m.estimate n ω) at h
            have hz : S (m.estimate n ω)=0 := hroot.2
            change 0<S t at hs
            linarith
    · have hright : ∃ i : Fin n,s.obs i ω≤t := by
        by_contra! h
        exact ht (fun i ↦ ⟨h i,lt_of_not_ge (fun hi ↦ hleft ⟨i,hi⟩)⟩)
      obtain ⟨i,hi⟩ := hright
      have hnot : ¬t<m.estimate n ω := by linarith [(hroot.1 i).1]
      exact iff_of_false hnot (fun h ↦ h.elim hleft (fun h ↦ ht h.1))


open Threshold

noncomputable def subuniformReflectedSample {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) : IIDSample P (law (subuniformParam l)) :=
  { obs := fun i ω ↦ 2-s.obs i ω
    independent := (mapSample s (fun x : ℝ ↦ 2-x) (by fun_prop)).independent
    law := fun i ↦ by
      have h := (mapSample s (fun x : ℝ ↦ 2-x) (by fun_prop)).law i
      change HasLaw (fun ω ↦ 2-s.obs i ω) ((law (subuniformParam l)).map (fun x : ℝ ↦ 2-x)) P at h
      rw [subuniform_reflect_law hl h1] at h
      exact h }

theorem subuniform_minimum_limit {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) :
    let := weibullExtremeLaw_probability (α:=1/l) (by norm_num : (0:ℝ)<1)
    TendstoInDistribution (fun n ω ↦ Edge.scale 1 (1/l) n*sampleMin s n ω)
      atTop id (fun _ ↦ P) (weibullExtremeLaw 1 (1/l)) := by
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  have h := (subuniform_edge_law hl h1).1
  have h' : Tendsto (fun d ↦ cdf (law (subuniformParam l)) (0+d)/d^(1/l))
      (𝓝[>] (0:ℝ)) (𝓝 1) := by simpa only [zero_add,cdf_eq_real] using h.tail
  have H := lower_endpoint_power_limit s (by norm_num : (0:ℝ)<1) (one_div_pos.mpr hl) h'
  simpa only [Edge.scale,one_mul,sub_zero] using H

/-- Feasibility alone localizes the actual held-scale location fit at
the fractional power rate; no assumed tightness or compact argmax. -/
theorem fractionalLocation_tight {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (m : EstimatorSequence Ω ℝ)
    (hm : FractionalLocationFits s m) :
    BoundedInProbability P (fun n ω ↦ Edge.scale 1 (1/l) n*m.estimate n ω) := by
  let r := Edge.scale 1 (1/l)
  let S := subuniformReflectedSample hl h1 s
  let := weibullExtremeLaw_probability (α:=1/l) (by norm_num : (0:ℝ)<1)
  have h1' := boundedInProbability_of_limit (subuniform_minimum_limit hl h1 s)
  have h2' := boundedInProbability_of_limit (subuniform_minimum_limit hl h1 S)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨A,hA,hAs⟩ := h1' (η/2) hη2
  obtain ⟨B,hB,hBs⟩ := h2' (η/2) hη2
  refine ⟨max A B, hA.trans (le_max_left _ _),?_⟩
  filter_upwards [hAs,hBs,eventually_gt_atTop (0:ℕ)] with n hnA hnB hn
  have hr : 0<r n := Edge.scale_pos (subuniform_edge_law hl h1).1 hn
  let E := {ω | A<‖r n*sampleMin s n ω‖}
  let F := {ω | B<‖r n*sampleMin S n ω‖}
  have hsub : {ω | max A B<‖r n*m.estimate n ω‖}≤ᵐ[P] E∪F := by
    filter_upwards [fractionalLocation_fit_root hl h1 s m hm hn] with ω hw
    intro hω
    by_contra hbad
    have hE : ‖r n*sampleMin s n ω‖≤A := le_of_not_gt fun h ↦ hbad (Or.inl h)
    have hF : ‖r n*sampleMin S n ω‖≤B := le_of_not_gt fun h ↦ hbad (Or.inr h)
    have hmin : m.estimate n ω<sampleMin s n ω := by
      rw [sampleMin_eq_fin s hn ω]
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i ω)).2
      rw [←hi]
      exact (hw.1 i).1
    have hmin' : -m.estimate n ω<sampleMin S n ω := by
      rw [sampleMin_eq_fin S hn ω]
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ S.obs i ω)).2
      rw [←hi]
      change -m.estimate n ω<2-s.obs i ω
      linarith [(hw.1 i).2]
    have hR : |r n*m.estimate n ω|≤max A B := by
      apply abs_le.mpr
      rw [Real.norm_eq_abs] at hE hF
      constructor
      · have h := (mul_lt_mul_of_pos_left hmin' hr).le.trans ((le_abs_self _).trans hF)
        linarith [le_max_right A B]
      · exact (mul_lt_mul_of_pos_left hmin hr).le.trans
          ((le_abs_self _).trans (hE.trans (le_max_left A B)))
    exact hω.not_ge (by simpa only [Real.norm_eq_abs] using hR)
  exact (measure_mono_ae hsub).trans_lt ((measure_union_le E F).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hnA hnB))

end Asymptotics.TukeyLambdaRegular
end
