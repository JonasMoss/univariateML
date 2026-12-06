module

public import Asymptotics.Families.BBinomGrowingLocal
public import Asymptotics.Families.GrowingSizeProductLocal
import all Asymptotics.Families.BBinomGrowingFace
import all Asymptotics.Families.BBinomGrowingSeam
import all Asymptotics.Families.BBinomGrowingLocal
import all Asymptotics.Families.BNBinomNegativeBinomialFace
import all Asymptotics.Families.NbinomHeldProb
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.MeasureTheory.Function.Floor

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.BBinomGrowingFace
noncomputable section
open Face FaceHessianCommon DiscreteGrowingSizeFace
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {a q : ℝ} (ha : 0<a) (hq : 0<q) (s : IIDSample P (law a q))

def U := normalizedScore s (fun k ↦ score a q k (truth q))
def J := op (information a q)
def A := productContrast s (mass a) (truth q) (J (a:=a) (q:=q)) (U s)

include ha hq in
theorem truth_product_positive (n : ℕ) (w : Ω) :
    0<productLikelihood s (mass a) n w (truth q) :=
  Finset.prod_pos fun i _ ↦ truth_positive ha hq _

include ha in
theorem product_positive_iff {p : V} (hp : p∈domain) (n : ℕ) (w : Ω) :
    0<productLikelihood s (mass a) n w p ↔ ∀ i∈Finset.range n,0<mass a (s.obs i w) p := by
  unfold productLikelihood
  constructor
  · intro h i hi
    by_contra! hn
    have hz : mass a (s.obs i w) p=0 := le_antisymm hn (mass_nonneg ha hp _)
    rw [Finset.prod_eq_zero hi hz] at h
    exact lt_irrefl _ h
  · exact Finset.prod_pos

include ha in
theorem log_product_eq {p : V} (hp : p∈domain) (n : ℕ) (w : Ω)
    (hpos : 0<productLikelihood s (mass a) n w p) :
    log (productLikelihood s (mass a) n w p)=sampleLogLikelihood s (fun k p ↦ log (mass a k p)) n w p := by
  unfold productLikelihood sampleLogLikelihood
  exact log_prod (fun i hi ↦ ((product_positive_iff ha s hp n w).mp hpos i hi).ne')

theorem local_near {n : ℕ} {h : V} {r : ℝ} (hr : 0<r) (hrq : r≤q/4)
    (hh : ‖h‖≤scale n*r) :
    (localMap (truth q) n h) 1<(localMap (truth q) n h) 0 ∧ q/2≤(localMap (truth q) n h) 0 := by
  let v : V := (scale n)⁻¹ • h
  have hs := scale_pos n
  have hv : ‖v‖≤r := by
    rw [show v=(scale n)⁻¹ • h from rfl,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_le_iff₀ hs).mpr (by linarith)
  have h0 := (abs_le.mp ((PiLp.norm_apply_le v 0).trans hv)).1
  have h1 := (abs_le.mp ((PiLp.norm_apply_le v 1).trans hv)).2
  change 0+v 1<q+v 0 ∧ q/2≤q+v 0
  constructor <;> linarith

include ha hq in
theorem contrast_lower {n : ℕ} {h : V} (w : Ω)
    (hh : localMap (truth q) n h∈domain)
    (hnear : (localMap (truth q) n h) 1<(localMap (truth q) n h) 0)
    (h0 : q/2≤(localMap (truth q) n h) 0)
    (hprod : 0<productLikelihood s (mass a) n w (localMap (truth q) n h)) :
    contrast s (smoothLog a q) (truth q) n w h≤A s n w h := by
  unfold A productContrast
  rw [if_pos hprod,log_product_eq ha s (truth_mem hq) n w (truth_product_positive ha hq s n w),
    log_product_eq ha s hh n w hprod]
  have he : sampleLogLikelihood s (smoothLog a q) n w (truth q)=
      sampleLogLikelihood s (fun k p ↦ log (mass a k p)) n w (truth q) := by
    unfold sampleLogLikelihood
    apply Finset.sum_congr rfl
    intro i hi
    exact (smooth_log_eq ha hq (truth_mem hq) (by simpa [truth] using hq)
      (by change q/2≤q; linarith) _ (by change 0*(s.obs i w:ℝ)≤1/2; norm_num)).symm
  unfold contrast
  rw [he]
  apply sub_le_sub_left
  unfold sampleLogLikelihood
  apply Finset.sum_le_sum
  intro i hi
  have hm := (product_positive_iff ha s hh n w).mp hprod i hi
  exact smooth_log_ge ha hq hh hnear h0 _ ((mass_positive_support ha hh _).mp hm)

include ha hq in
theorem contrast_exact {n : ℕ} {h : V} (w : Ω)
    (hh : localMap (truth q) n h∈domain)
    (hnear : (localMap (truth q) n h) 1<(localMap (truth q) n h) 0)
    (h0 : q/2≤(localMap (truth q) n h) 0)
    (hcounts : ∀ i∈Finset.range n,(localMap (truth q) n h) 1*(s.obs i w:ℝ)≤1/2) :
    A s n w h=contrast s (smoothLog a q) (truth q) n w h := by
  have hp : 0<productLikelihood s (mass a) n w (localMap (truth q) n h) :=
    (product_positive_iff ha s hh n w).mpr fun i hi ↦
      (mass_positive_support ha hh _).mpr ((hcounts i hi).trans (by norm_num))
  unfold A productContrast
  rw [if_pos hp,log_product_eq ha s (truth_mem hq) n w (truth_product_positive ha hq s n w),
    log_product_eq ha s hh n w hp]
  unfold contrast sampleLogLikelihood
  congr 1
  · apply Finset.sum_congr rfl
    intro i hi
    exact smooth_log_eq ha hq (truth_mem hq) (by simpa [truth] using hq)
      (by change q/2≤q; linarith) _ (by change 0*(s.obs i w:ℝ)≤1/2; norm_num)
  · apply Finset.sum_congr rfl
    intro i hi
    exact smooth_log_eq ha hq hh hnear h0 _ (hcounts i hi)

theorem scale_tendsto : Tendsto scale atTop atTop := CMBGrowingFace.scale_tendsto

def fourth (k : ℕ) : ℝ := ((k:ℝ)+1)^4

include ha hq in
theorem fourth_event :
    ∃ B>0, ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ empiricalMean s fourth n w≤B := by
  let b := ∫ k,fourth k ∂law a q
  let B := b+1
  have hB : 0<B := by
    have hb : 0≤b := integral_nonneg fun k ↦ by unfold fourth; positivity
    dsimp [B]; linarith
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ empiricalMean s fourth n w≤B}
  refine ⟨B,hB,G,?_,fun n w hw ↦ hw⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · have hm : AEMeasurable (empiricalMean s fourth n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (show Measurable fourth from Measurable.of_discrete).comp_aemeasurable
          (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      simpa [G,hn] using nullMeasurableSet_le hm (aemeasurable_const (b:=B))
    · simp [G,hn]
  · have hi : Integrable fourth (law a q) :=
      BNBinomNegativeBinomialFace.truth_power_integrable ha (inv_pos.mpr hq) (by decide : (4:ℕ)≤6)
    filter_upwards [s.empiricalMean_tendsto_ae Measurable.of_discrete hi] with w hw
    filter_upwards [eventually_gt_atTop (0:ℕ),hw.eventually (Iio_mem_nhds (show b<B by dsimp [B]; linarith))] with n hn hb
    exact ⟨hn,hb.le⟩

theorem sum_fourth_bound {n : ℕ} (hn : 0<n) (w : Ω) {B : ℝ}
    (hB : empiricalMean s fourth n w≤B) :
    ∑ i∈Finset.range n,fourth (s.obs i w)≤(n:ℝ)*B := by
  unfold empiricalMean at hB
  rw [smul_eq_mul,← div_eq_inv_mul] at hB
  exact (div_le_iff₀ (by positivity : 0<(n:ℝ))).mp hB |>.trans_eq (mul_comm _ _)

theorem small_counts {n : ℕ} (hn : 0<n) (w : Ω) {B R : ℝ} (hB0 : 0<B) (hR : 0<R)
    (hB : empiricalMean s fourth n w≤B) (hnlarge : 16*R^4*B<(n:ℝ))
    {h : V} (hh : localMap (truth q) n h∈domain) (hRh : ‖h‖≤R) :
    ∀ i∈Finset.range n,(localMap (truth q) n h) 1*(s.obs i w:ℝ)≤1/2 := by
  have hs := scale_pos n
  have hs2 : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have ht : 0≤(localMap (truth q) n h) 1 := lattice_nonneg hh.2
  have htR : (localMap (truth q) n h) 1≤R/scale n := by
    change 0+(scale n)⁻¹*h 1≤_
    rw [zero_add,← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right ((le_abs_self _).trans ((PiLp.norm_apply_le h 1).trans hRh)) hs.le
  intro i hi
  let k : ℝ := s.obs i w
  have hk : 0≤k := Nat.cast_nonneg _
  have hk4 : k^4≤(n:ℝ)*B := by
    calc
      _ ≤ (k+1)^4 := pow_le_pow_left₀ hk (by linarith) 4
      _ ≤ ∑ j∈Finset.range n,fourth (s.obs j w) :=
        Finset.single_le_sum (f:=fun j ↦ fourth (s.obs j w)) (fun j _ ↦ by unfold fourth; positivity) hi
      _ ≤ _ := sum_fourth_bound s hn w hB
  have hkr : R*k≤scale n/2 := by
    by_contra! hbad
    have h4 := pow_lt_pow_left₀ hbad (by positivity : 0≤scale n/2) (by norm_num : 4≠0)
    have hsc4 : scale n^4=(n:ℝ)^2 := by rw [show (4:ℕ)=2*2 by norm_num,pow_mul,hs2]
    rw [div_pow,hsc4,mul_pow] at h4
    have hb := mul_le_mul_of_nonneg_left hk4 (show 0≤R^4 by positivity)
    have hlarge := mul_lt_mul_of_pos_right hnlarge (show 0<(n:ℝ) by positivity)
    nlinarith
  have he : R/scale n*k≤1/2 := by rw [div_mul_eq_mul_div]; exact (div_le_iff₀ hs).mpr (by linarith)
  exact (mul_le_mul_of_nonneg_right htR hk).trans he

include ha hq in
theorem local_expansions {D : Set V} (hD : D⊆domain) :
    UniformExpansion P (localDomain D (truth q)) (A s) (J (a:=a) (q:=q)) (U s) ∧
    ProductLowerExpansion s (mass a) (truth q) (J (a:=a) (q:=q)) (U s) D
      (matrixInformation (scoreMoments ha hq).posDef).curvature := by
  let I := matrixInformation (scoreMoments ha hq).posDef
  obtain ⟨H⟩ := localLikelihood_exists ha hq
  have hE := joint_expansions H (mean_hessian ha hq) I s (D:=D)
  constructor
  · intro R ε hε
    let R' := max 1 R
    have hR : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
    obtain ⟨B,hB,G,hG,hgood⟩ := fourth_event ha hq s
    let S (n : ℕ) := {w | ∃ h∈localDomain D (truth q) n,‖h‖≤R ∧
      ε≤|contrast s (smoothLog a q) (truth q) n w h-criterion (J (a:=a) (q:=q)) (U s n w) h|}
    have hS : Tendsto (fun n ↦ P (S n)) atTop (𝓝 0) := hE.1 R ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun n ↦ P (S n)+P (G n)ᶜ) atTop (𝓝 0) by simpa using hS.add hG)
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (4*R'/q)),
      (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (16*R'^4*B))]
      with n hns hnl
    refine (measure_mono (t:=S n∪(G n)ᶜ) ?_).trans (measure_union_le _ _)
    rintro w ⟨h,hh,hRh,hbad⟩
    by_contra hfail
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hfail
    obtain ⟨hn,hfour⟩ := hgood n w hfail.2
    have hRh' : ‖h‖≤R' := hRh.trans (le_max_right _ _)
    have hsmall : ‖h‖≤scale n*(q/4) := by
      have h := (div_lt_iff₀ hq).mp hns
      linarith
    have ⟨hnear,h0⟩ := local_near (q:=q) (by positivity : 0<q/4) le_rfl hsmall
    have hcounts := small_counts s hn w hB hR hfour hnl (hD hh) hRh'
    rw [contrast_exact ha hq s w (hD hh) hnear h0 hcounts] at hbad
    exact hfail.1 ⟨h,hh,hRh,hbad⟩
  · obtain ⟨r,hr,he⟩ := hE.2
    let ρ := min r (q/4)
    have hρ : 0<ρ := lt_min hr (by positivity)
    refine ⟨ρ,hρ,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ zero_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩
    have hsmall' : ‖h‖≤scale n*r :=
      hsmall.trans (mul_le_mul_of_nonneg_left (min_le_left _ _) (scale_pos n).le)
    have ⟨hnear,h0⟩ := local_near (q:=q) hρ (min_le_right _ _) hsmall
    change I.curvature/4*‖h‖^2≤criterion (J (a:=a) (q:=q)) (U s n w) h-A s n w h at hbad
    by_cases hprod : 0<productLikelihood s (mass a) n w (localMap (truth q) n h)
    · have hb := contrast_lower ha hq s w (hD hh) hnear h0 hprod
      refine ⟨h,hh,hpos,hsmall',?_⟩
      have hb' := hbad.trans (sub_le_sub_left hb (criterion (J (a:=a) (q:=q)) (U s n w) h))
      change I.curvature/4*‖h‖^2≤|contrast s (smoothLog a q) (truth q) n w h-
        criterion (J (a:=a) (q:=q)) (U s n w) h|
      exact hb'.trans (by rw [← neg_sub]; exact neg_le_abs _)
    · have hle : criterion (J (a:=a) (q:=q)) (U s n w) h≤A s n w h := by
        unfold A productContrast
        rw [if_neg hprod]
        exact le_max_right _ _
      have hpos' : 0<I.curvature/4*‖h‖^2 := by have := I.positive; positivity
      linarith

def nullDomain : Set V := domain∩{p | p 1=0}

theorem null_truth {q : ℝ} (hq : 0<q) : truth q∈nullDomain := ⟨truth_mem hq,rfl⟩
theorem null_subset : nullDomain⊆domain := inter_subset_left

include ha hq in
theorem consistent_restricted {D : Set V} (hD : D⊆domain) (hp : truth q∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s (mass a) D m) :
    Consistent P m.estimate (truth q) :=
  product_consistent_of_mass_recovery hp (truth_positive ha hq) (truth_singleton ha hq)
    (truth_integrable ha hq) (fun p hp ↦ ⟨mass_nonneg ha (hD hp),normalized ha (hD hp)⟩)
    (Finset.range 3) (fun _ hε ↦ by
      obtain ⟨δ,hδ,h⟩ := mass_separation ha hq hε
      exact ⟨δ,hδ,fun p hp ↦ h p (hD hp)⟩) s m hm

include ha hq in
theorem score_limit :
    TendstoInDistribution (U s) atTop (J (a:=a) (q:=q) : V→V) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹) :=
  score_clt (p:=truth q) (g:=fun k _ ↦ score a q k (truth q)) (scoreMoments ha hq) s

include ha hq in
theorem bounded_product {D : Set V} (hD : D⊆domain) (hp : truth q∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s (mass a) D m) :
    BoundedInProbability P (rootNError m.estimate (truth q)) :=
  product_bounded_of_consistent s (mass a) (truth q) (J (a:=a) (q:=q)) (U s) hp
    (matrixInformation (scoreMoments ha hq).posDef) (truth_product_positive ha hq s)
    (boundedInProbability_of_limit (score_limit ha hq s)) (local_expansions ha hq s hD).2 m hm
    (consistent_restricted ha hq s hD hp m hm)

theorem local_subset_halfspace' (q : ℝ) (n : ℕ) : localDomain domain (truth q) n⊆halfspace :=
  fun _ hp ↦ local_subset_halfspace (p:=truth q) rfl n hp.2

theorem local_rate_positive {q : ℝ} {R : ℝ} (hq : 0<q) {n : ℕ} (hn : R/q<scale n)
    {h : V} (hh : ‖h‖≤R) : 0<(localMap (truth q) n h) 0 := by
  change 0<q+(scale n)⁻¹*h 0
  have h0 := (abs_le.mp ((PiLp.norm_apply_le h 0).trans hh)).1
  have h1 := (div_lt_iff₀ hq).mp hn
  have hs := scale_pos n
  rw [← div_eq_inv_mul]
  have h2 := (lt_div_iff₀ hs).mpr (show -q*scale n<h 0 by linarith)
  linarith

theorem domain_recovers {q : ℝ} (hq : 0<q) : Recovers (localDomain domain (truth q)) halfspace := by
  intro R ε hε
  filter_upwards [lattice_recovers (p:=truth q) rfl R ε hε,
    scale_tendsto.eventually (eventually_gt_atTop ((R+ε)/q))] with n hn hns
  intro b hb hR
  obtain ⟨x,hx,hclose⟩ := hn b hb hR
  have hxR : ‖x‖≤R+ε := by
    have h := norm_add_le (x-b) b
    rw [sub_add_cancel] at h
    linarith
  exact ⟨x,⟨local_rate_positive hq hns hxR,hx⟩,hclose⟩

def nullCone : Set V := {h | h 1=0}
theorem null_closed : IsClosed nullCone := isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const
theorem null_convex : Convex ℝ nullCone := FaceHessianCommon.coordinateNull_convex 1
theorem null_zero : (0:V)∈nullCone := rfl

theorem local_subset_null (q : ℝ) (n : ℕ) : localDomain nullDomain (truth q) n⊆nullCone := by
  intro h hh
  have hh' : (localMap (truth q) n h) 1=0 := hh.2
  change 0+(scale n)⁻¹*h 1=0 at hh'
  rw [zero_add,mul_eq_zero] at hh'
  exact hh'.resolve_left (inv_ne_zero (scale_pos n).ne')

theorem null_recovers {q : ℝ} (hq : 0<q) : Recovers (localDomain nullDomain (truth q)) nullCone := by
  intro R ε hε
  filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (R/q))] with n hn
  intro b hb hR
  have ht : (localMap (truth q) n b) 1=0 := by
    change 0+(scale n)⁻¹*b 1=0
    rw [show b 1=0 from hb,mul_zero,add_zero]
  have hq' := local_rate_positive hq hn hR
  exact ⟨b,⟨⟨hq',Or.inl ht⟩,ht⟩,by simpa using hε⟩

include ha hq in
theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass a) domain m) :
    let I := matrixInformation (scoreMoments ha hq).posDef
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth q) ∧
    TendstoInDistribution (rootNError m.estimate (truth q)) atTop
      (b ∘ (J (a:=a) (q:=q) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹) := by
  let I := matrixInformation (scoreMoments ha hq).posDef
  have hCLT := score_limit ha hq s
  obtain ⟨he,hval⟩ := compare halfspace_closed halfspace_convex halfspace_zero I
    (local_subset_halfspace' q) (domain_recovers hq) (boundedInProbability_of_limit hCLT)
    (local_expansions ha hq s Subset.rfl).1
    (product_minimizes_local s (mass a) (truth q) (J (a:=a) (q:=q)) (U s)
      (truth_mem hq) (truth_product_positive ha hq s) m hm)
    (bounded_product ha hq s Subset.rfl (truth_mem hq) m hm)
  refine ⟨consistent ha hq s m hm,?_⟩
  exact limit_of_sub_tendstoInMeasure
    (hCLT.continuous_comp (argmax_lipschitz halfspace_closed halfspace_convex halfspace_zero I).continuous)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const (truth q)).aemeasurable.const_smul (sqrt (n:ℝ))) he

theorem finite_mass_measurable (a : ℝ) (k : ℕ) :
    Measurable (fun x : ℝ×ℕ ↦ UnivariateML.Discrete4BBinom.mass x.2 k a x.1) := by
  apply measurable_from_prod_countable_left
  intro N
  change Measurable (fun x : ℝ ↦ ((N.choose k:ℝ)*(∏ j∈Finset.range k,(a+(j:ℝ))))*
    (∏ j∈Finset.range (N-k),(x+(j:ℝ)))/(∏ j∈Finset.range N,(a+x+(j:ℝ))))
  have h1 : Measurable (fun x : ℝ ↦ ∏ j∈Finset.range (N-k),(x+(j:ℝ))) :=
    Finset.measurable_fun_prod _ fun j _ ↦ measurable_id.add_const (j:ℝ)
  have h2 : Measurable (fun x : ℝ ↦ ∏ j∈Finset.range N,(a+x+(j:ℝ))) :=
    Finset.measurable_fun_prod _ fun j _ ↦ (measurable_const (a:=a)).add measurable_id |>.add_const (j:ℝ)
  exact (h1.const_mul ((N.choose k:ℝ)*(∏ j∈Finset.range k,(a+(j:ℝ))))).div h2

theorem nb_mass_measurable (a : ℝ) (k : ℕ) :
    Measurable (fun p : V ↦ BNBinomNegativeBinomialFace.mass (nb a p) k) := by
  have he : (fun p : V ↦ BNBinomNegativeBinomialFace.mass (nb a p) k)=fun p ↦
      exp (NbinomHeldProb.logMass ((1+(p 0)⁻¹)⁻¹) k a) := by
    funext p
    unfold BNBinomNegativeBinomialFace.mass
    rw [if_pos (show nb a p 2=0 from rfl)]
    rfl
  rw [he]
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).measurable
  have hp : Measurable (fun p : V ↦ (1+(p 0)⁻¹)⁻¹) :=
    (measurable_const.add h0.inv).inv
  unfold NbinomHeldProb.logMass
  have hp1 : Measurable (fun p : V ↦ a*log ((1+(p 0)⁻¹)⁻¹)) := hp.log.const_mul a
  have hp2 : Measurable (fun p : V ↦ (k:ℝ)*log (1-(1+(p 0)⁻¹)⁻¹)) :=
    ((measurable_const (a:=(1:ℝ))).sub hp).log.const_mul (k:ℝ)
  have hc : Measurable (fun _ : V ↦ ∑ j∈Finset.range k,log (a+(j:ℝ))) := measurable_const
  exact (((hc.add hp1).add hp2).sub_const (log (k.factorial:ℝ))).exp

theorem mass_measurable (a : ℝ) (k : ℕ) : Measurable (mass a k) := by
  have hsize : Measurable size := ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).measurable.inv).nat_floor
  have hb : Measurable beta := by
    unfold beta
    exact (PiLp.continuous_apply 2 _ 0).measurable.mul ((measurable_of_countable (fun n : ℕ ↦ (n:ℝ))).comp hsize)
  have hzero : MeasurableSet {p : V | p 1=0} :=
    (isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const).measurableSet
  have hf : Measurable (fun p : V ↦ UnivariateML.Discrete4BBinom.mass (size p) k a (beta p)) := by
    have hg : Measurable (fun p : V ↦ (beta p,size p)) := hb.prodMk hsize
    change Measurable ((fun x : ℝ×ℕ ↦ UnivariateML.Discrete4BBinom.mass x.2 k a x.1) ∘ (fun p : V ↦ (beta p,size p)))
    exact (finite_mass_measurable a k).comp hg
  have he : mass a k = fun p : V ↦ if p∈{p : V | p 1=0} then BNBinomNegativeBinomialFace.mass (nb a p) k
      else UnivariateML.Discrete4BBinom.mass (size p) k a (beta p) := by
    funext p
    rfl
  rw [he]
  exact (nb_mass_measurable a k).ite hzero hf

theorem joint_mass_measurable (a : ℝ) : Measurable (fun x : V×ℕ ↦ mass a x.2 x.1) := by
  apply measurable_from_prod_countable_left
  intro k
  exact mass_measurable a k

theorem product_measurable (f : Ω→V) (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ log (productLikelihood s (mass a) n w (f w))) P := by
  apply AEMeasurable.log
  unfold productLikelihood
  apply Finset.aemeasurable_fun_prod
  intro i _
  exact (joint_mass_measurable a).comp_aemeasurable (hf.prodMk (s.law i).aemeasurable)

include ha hq in
theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass a) domain m) (hf : ProductMaximizes s (mass a) nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s (mass a) n w (m.estimate n w))-
      log (productLikelihood s (mass a) n w (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw := by
  let v := EuclideanSpace.basisFun (Fin 2) ℝ 1
  have hv : v≠0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 1) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hhalf : halfspace={h : V | 0≤⟪v,h⟫_ℝ} := by
    ext h
    change 0≤h 1 ↔ 0≤⟪v,h⟫_ℝ
    rw [EuclideanSpace.basisFun_inner]
  have hnull : nullCone={h : V | ⟪v,h⟫_ℝ=0} := by
    ext h
    change h 1=0 ↔ ⟪v,h⟫_ℝ=0
    rw [EuclideanSpace.basisFun_inner]
  exact profile_product_lr s (mass a) (truth q) (U s) (scoreMoments ha hq).posDef
    (score_limit ha hq s) (truth_mem hq) (null_truth hq) (truth_product_positive ha hq s)
    halfspace_closed null_closed halfspace_convex null_convex halfspace_zero null_zero
    hv hhalf hnull (local_subset_halfspace' q) (domain_recovers hq) (local_subset_null q) (null_recovers hq)
    (local_expansions ha hq s Subset.rfl).1 (local_expansions ha hq s null_subset).1 m f hm hf
    (bounded_product ha hq s Subset.rfl (truth_mem hq) m hm)
    (bounded_product ha hq s null_subset (null_truth hq) f hf)
    (fun n ↦ (product_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (product_measurable s _ (f.measurable_estimate n).aemeasurable n))

end
end Asymptotics.BBinomGrowingFace
end
