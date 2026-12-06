module

public import Asymptotics.Families.BBinomFreeGrowingLocal
public import Asymptotics.Families.BBinomFreeGrowingProduct
public import Asymptotics.Families.BBinomGrowingLimit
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
namespace Asymptotics.BBinomFreeGrowingFace
noncomputable section
open Face FaceHessianCommon DiscreteGrowingSizeFace BBinomFreeGrowingProduct
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem mass_positive_support {p : V} (hp : p∈domain) (k : ℕ) :
    0<mass k p ↔ p 2*(k:ℝ)≤1 :=
  BBinomGrowingFace.mass_positive_support hp.1 hp.2 k

theorem ambient_log_ge {a q : ℝ} (hq : 0<q) {p : V} (hp : p∈domain)
    (hA : a/2≤p 0) (hnear : p 2<p 1) (h0 : q/2≤p 1) (k : ℕ) (hk : p 2*(k:ℝ)≤1) :
    log (mass k p)≤ambientLog a q k p := by
  rw [ambient_eq hA]
  exact smooth_log_ge hq hp hnear h0 k hk

theorem ambient_log_eq {a q : ℝ} (hq : 0<q) {p : V} (hp : p∈domain)
    (hA : a/2≤p 0) (hnear : p 2<p 1) (h0 : q/2≤p 1) (k : ℕ) (hk : p 2*(k:ℝ)≤1/2) :
    log (mass k p)=ambientLog a q k p := by
  rw [ambient_eq hA]
  exact smooth_log_eq hq hp hnear h0 k hk

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {a q : ℝ} (ha : 0<a) (hq : 0<q) (s : IIDSample P (BBinomGrowingFace.law a q))

def U := normalizedScore s (fun k ↦ score a q k)
def J := op (information a q)
def A := BBinomFreeGrowingProduct.productContrast s mass (truth a q) (J (a:=a) (q:=q)) (U s)

include ha hq in
theorem truth_product_positive (n : ℕ) (w : Ω) :
    0<productLikelihood s mass n w (truth a q) :=
  Finset.prod_pos fun _i _ ↦ truth_positive ha hq _

theorem product_positive_iff {p : V} (hp : p∈domain) (n : ℕ) (w : Ω) :
    0<productLikelihood s mass n w p ↔ ∀ i∈Finset.range n,0<mass (s.obs i w) p := by
  unfold productLikelihood
  constructor
  · intro h i hi
    by_contra! hn
    have hz : mass (s.obs i w) p=0 := le_antisymm hn (mass_nonneg hp _)
    rw [Finset.prod_eq_zero hi hz] at h
    exact lt_irrefl _ h
  · exact Finset.prod_pos

theorem log_product_eq {p : V} (hp : p∈domain) (n : ℕ) (w : Ω)
    (hpos : 0<productLikelihood s mass n w p) :
    log (productLikelihood s mass n w p)=sampleLogLikelihood s (fun k p ↦ log (mass k p)) n w p := by
  unfold productLikelihood sampleLogLikelihood
  exact log_prod (fun i hi ↦ ((product_positive_iff s hp n w).mp hpos i hi).ne')

theorem local_near {n : ℕ} {h : V} {r : ℝ} (_hr : 0<r) (hra : r≤a/4) (hrq : r≤q/4)
    (ha : 0<a) (hq : 0<q) (hh : ‖h‖≤scale n*r) :
    a/2≤(localMap (truth a q) n h) 0 ∧
    (localMap (truth a q) n h) 2<(localMap (truth a q) n h) 1 ∧
    q/2≤(localMap (truth a q) n h) 1 := by
  let v : V := (scale n)⁻¹ • h
  have hs := scale_pos n
  have hv : ‖v‖≤r := by
    rw [show v=(scale n)⁻¹ • h from rfl,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_le_iff₀ hs).mpr (by linarith)
  have h0 := (abs_le.mp ((PiLp.norm_apply_le v 0).trans hv)).1
  have h1 := (abs_le.mp ((PiLp.norm_apply_le v 1).trans hv)).1
  have h2 := (abs_le.mp ((PiLp.norm_apply_le v 2).trans hv)).2
  change a/2≤a+v 0 ∧ 0+v 2<q+v 1 ∧ q/2≤q+v 1
  exact ⟨by linarith,by linarith,by linarith⟩

include ha hq in
theorem contrast_lower {n : ℕ} {h : V} (w : Ω)
    (hh : localMap (truth a q) n h∈domain)
    (hA : a/2≤(localMap (truth a q) n h) 0)
    (hnear : (localMap (truth a q) n h) 2<(localMap (truth a q) n h) 1)
    (h0 : q/2≤(localMap (truth a q) n h) 1)
    (hprod : 0<productLikelihood s mass n w (localMap (truth a q) n h)) :
    contrast s (ambientLog a q) (truth a q) n w h≤A s n w h := by
  unfold A BBinomFreeGrowingProduct.productContrast
  rw [ite_eq_left hprod,log_product_eq s (truth_mem ha hq) n w (truth_product_positive ha hq s n w),
    log_product_eq s hh n w hprod]
  have he : sampleLogLikelihood s (ambientLog a q) n w (truth a q)=
      sampleLogLikelihood s (fun k p ↦ log (mass k p)) n w (truth a q) := by
    unfold sampleLogLikelihood
    apply Finset.sum_congr rfl
    intro i hi
    exact (ambient_log_eq hq (truth_mem ha hq) (by change a/2≤a; linarith) (by simpa [truth] using hq)
      (by change q/2≤q; linarith) _ (by change 0*(s.obs i w:ℝ)≤1/2; norm_num)).symm
  unfold contrast
  rw [he]
  apply sub_le_sub_left
  unfold sampleLogLikelihood
  apply Finset.sum_le_sum
  intro i hi
  have hm := (product_positive_iff s hh n w).mp hprod i hi
  exact ambient_log_ge hq hh hA hnear h0 _ ((mass_positive_support hh _).mp hm)

include ha hq in
theorem contrast_exact {n : ℕ} {h : V} (w : Ω)
    (hh : localMap (truth a q) n h∈domain)
    (hA : a/2≤(localMap (truth a q) n h) 0)
    (hnear : (localMap (truth a q) n h) 2<(localMap (truth a q) n h) 1)
    (h0 : q/2≤(localMap (truth a q) n h) 1)
    (hcounts : ∀ i∈Finset.range n,(localMap (truth a q) n h) 2*(s.obs i w:ℝ)≤1/2) :
    A s n w h=contrast s (ambientLog a q) (truth a q) n w h := by
  have hp : 0<productLikelihood s mass n w (localMap (truth a q) n h) :=
    (product_positive_iff s hh n w).mpr fun i hi ↦
      (mass_positive_support hh _).mpr ((hcounts i hi).trans (by norm_num))
  unfold A BBinomFreeGrowingProduct.productContrast
  rw [ite_eq_left hp,log_product_eq s (truth_mem ha hq) n w (truth_product_positive ha hq s n w),
    log_product_eq s hh n w hp]
  unfold contrast sampleLogLikelihood
  congr 1
  · apply Finset.sum_congr rfl
    intro i hi
    exact ambient_log_eq hq (truth_mem ha hq) (by change a/2≤a; linarith) (by simpa [truth] using hq)
      (by change q/2≤q; linarith) _ (by change 0*(s.obs i w:ℝ)≤1/2; norm_num)
  · apply Finset.sum_congr rfl
    intro i hi
    exact ambient_log_eq hq hh hA hnear h0 _ (hcounts i hi)

theorem scale_tendsto : Tendsto scale atTop atTop := CMBGrowingFace.scale_tendsto

def fourth (k : ℕ) : ℝ := ((k:ℝ)+1)^4

include ha hq in
theorem fourth_event :
    ∃ B>0, ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ empiricalMean s fourth n w≤B := by
  let b := ∫ k,fourth k ∂BBinomGrowingFace.law a q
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
  · have hi : Integrable fourth (BBinomGrowingFace.law a q) :=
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

theorem small_counts {n : ℕ} (hn : 0<n) (w : Ω) {B R : ℝ} (_hB0 : 0<B) (hR : 0<R)
    (hB : empiricalMean s fourth n w≤B) (hnlarge : 16*R^4*B<(n:ℝ))
    {h : V} (hh : localMap (truth a q) n h∈domain) (hRh : ‖h‖≤R) :
    ∀ i∈Finset.range n,(localMap (truth a q) n h) 2*(s.obs i w:ℝ)≤1/2 := by
  have hs := scale_pos n
  have hs2 : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have ht : 0≤(localMap (truth a q) n h) 2 := lattice_nonneg hh.2.2
  have htR : (localMap (truth a q) n h) 2≤R/scale n := by
    change 0+(scale n)⁻¹*h 2≤_
    rw [zero_add,← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right ((le_abs_self _).trans ((PiLp.norm_apply_le h 2).trans hRh)) hs.le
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
    UniformExpansion P (localDomain D (truth a q)) (A s) (J (a:=a) (q:=q)) (U s) ∧
    BBinomFreeGrowingProduct.ProductLowerExpansion s mass (truth a q) (J (a:=a) (q:=q)) (U s) D
      (matrixInformation (scoreMoments ha hq).posDef).curvature := by
  let I := matrixInformation (scoreMoments ha hq).posDef
  obtain ⟨H⟩ := localLikelihood_exists ha hq
  have hE := joint_expansions H (mean_hessian ha hq) I s (D:=D)
  have hgrad : (fun k ↦ gradientLog a q k (truth a q))=score a q := funext (gradient_truth ha hq)
  simp only [localTruth] at hE
  rw [hgrad] at hE
  constructor
  · intro R ε hε
    let R' := max 1 R
    have hR : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
    obtain ⟨B,hB,G,hG,hgood⟩ := fourth_event ha hq s
    let S (n : ℕ) := {w | ∃ h∈localDomain D (truth a q) n,‖h‖≤R ∧
      ε≤|contrast s (ambientLog a q) (truth a q) n w h-criterion (J (a:=a) (q:=q)) (U s n w) h|}
    have hS : Tendsto (fun n ↦ P (S n)) atTop (𝓝 0) := hE.1 R ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun n ↦ P (S n)+P (G n)ᶜ) atTop (𝓝 0) by simpa using hS.add hG)
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (4*R'/min a q)),
      (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (16*R'^4*B))]
      with n hns hnl
    refine (measure_mono (t:=S n∪(G n)ᶜ) ?_).trans (measure_union_le _ _)
    rintro w ⟨h,hh,hRh,hbad⟩
    by_contra hfail
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hfail
    obtain ⟨hn,hfour⟩ := hgood n w hfail.2
    have hRh' : ‖h‖≤R' := hRh.trans (le_max_right _ _)
    have hmin : 0<min a q := lt_min ha hq
    have hsmall : ‖h‖≤scale n*(min a q/4) := by
      have h := (div_lt_iff₀ hmin).mp hns
      linarith
    have ⟨hA,hnear,h0⟩ := local_near (a:=a) (q:=q) (div_pos (lt_min ha hq) (by norm_num))
      (div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num))
      (div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)) ha hq hsmall
    have hcounts := small_counts s hn w hB hR hfour hnl (hD hh) hRh'
    rw [contrast_exact ha hq s w (hD hh) hA hnear h0 hcounts] at hbad
    exact hfail.1 ⟨h,hh,hRh,hbad⟩
  · obtain ⟨r,hr,he⟩ := hE.2
    let ρ := min r (min a q/4)
    have hρ : 0<ρ := lt_min hr (div_pos (lt_min ha hq) (by norm_num))
    refine ⟨ρ,hρ,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ zero_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩
    have hsmall' : ‖h‖≤scale n*r :=
      hsmall.trans (mul_le_mul_of_nonneg_left (min_le_left _ _) (scale_pos n).le)
    have ⟨hA,hnear,h0⟩ := local_near (a:=a) (q:=q) hρ
      ((min_le_right _ _).trans (div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)))
      ((min_le_right _ _).trans (div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num))) ha hq hsmall
    change I.curvature/4*‖h‖^2≤criterion (J (a:=a) (q:=q)) (U s n w) h-A s n w h at hbad
    by_cases hprod : 0<productLikelihood s mass n w (localMap (truth a q) n h)
    · have hb := contrast_lower ha hq s w (hD hh) hA hnear h0 hprod
      refine ⟨h,hh,hpos,hsmall',?_⟩
      have hb' := hbad.trans (sub_le_sub_left hb (criterion (J (a:=a) (q:=q)) (U s n w) h))
      change I.curvature/4*‖h‖^2≤|contrast s (ambientLog a q) (truth a q) n w h-
        criterion (J (a:=a) (q:=q)) (U s n w) h|
      exact hb'.trans (by rw [← neg_sub]; exact neg_le_abs _)
    · have hle : criterion (J (a:=a) (q:=q)) (U s n w) h≤A s n w h := by
        unfold A BBinomFreeGrowingProduct.productContrast
        rw [ite_eq_right hprod]
        exact le_max_right _ _
      have hpos' : 0<I.curvature/4*‖h‖^2 := by have := I.positive; positivity
      linarith

def nullDomain : Set V := domain∩{p | p 2=0}
theorem null_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) : truth a q∈nullDomain :=
  ⟨truth_mem ha hq,rfl⟩
theorem null_subset : nullDomain⊆domain := inter_subset_left

include ha hq in
theorem score_limit :
    TendstoInDistribution (U s) atTop (J (a:=a) (q:=q) : V→V) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹) :=
  score_clt (p:=truth a q) (g:=fun k _ ↦ score a q k) (scoreMoments ha hq) s

include ha hq in
theorem bounded_product {D : Set V} (hD : D⊆domain) (hp : truth a q∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m) :
    BoundedInProbability P (rootNError m.estimate (truth a q)) :=
  BBinomFreeGrowingProduct.product_bounded_of_consistent s mass (truth a q) (J (a:=a) (q:=q)) (U s) hp
    (matrixInformation (scoreMoments ha hq).posDef) (truth_product_positive ha hq s)
    (boundedInProbability_of_limit (score_limit ha hq s)) (local_expansions ha hq s hD).2 m hm
    (consistent_restricted ha hq s hD hp m hm)

def halfspace : Set V := {h | 0≤h 2}
theorem halfspace_closed : IsClosed halfspace := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)
theorem halfspace_convex : Convex ℝ halfspace := coordinateDomain_convex 2
theorem halfspace_zero : (0:V)∈halfspace := by change (0:ℝ)≤0; exact le_rfl

theorem local_subset_halfspace' (a q : ℝ) (n : ℕ) : localDomain domain (truth a q) n⊆halfspace := by
  intro z hz
  have h := lattice_nonneg (show rest (localMap (truth a q) n z)∈latticeDomain from hz.2.2)
  change 0≤0+(scale n)⁻¹*z 2 at h
  rw [zero_add] at h
  exact nonneg_of_mul_nonneg_right h (inv_pos.mpr (scale_pos n))

theorem local_positive {a q R : ℝ} (ha : 0<a) (hq : 0<q) {n : ℕ}
    (hn : R/min a q<scale n) {h : V} (hh : ‖h‖≤R) :
    0<(localMap (truth a q) n h) 0 ∧ 0<(localMap (truth a q) n h) 1 := by
  have hmin : 0<min a q := lt_min ha hq
  have h0 := (abs_le.mp ((PiLp.norm_apply_le h 0).trans hh)).1
  have h1 := (abs_le.mp ((PiLp.norm_apply_le h 1).trans hh)).1
  have hs := scale_pos n
  have ht := (div_lt_iff₀ hmin).mp hn
  have ha' := mul_le_mul_of_nonneg_right (min_le_left a q) hs.le
  have hq' := mul_le_mul_of_nonneg_right (min_le_right a q) hs.le
  change 0<a+(scale n)⁻¹*h 0 ∧ 0<q+(scale n)⁻¹*h 1
  rw [← div_eq_inv_mul,← div_eq_inv_mul]
  constructor
  · have h := (lt_div_iff₀ hs).mpr (show -a*scale n<h 0 by linarith)
    linarith
  · have h := (lt_div_iff₀ hs).mpr (show -q*scale n<h 1 by linarith)
    linarith

theorem domain_recovers {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    Recovers (localDomain domain (truth a q)) halfspace := by
  intro R ε hε
  filter_upwards [scale_tendsto.eventually (eventually_gt_atTop ((max 1 R)^2/ε)),
    scale_tendsto.eventually (eventually_gt_atTop ((R+ε)/min a q))] with n hn hns
  intro b hb hR
  have hb1 : 0≤b 2 := hb
  let S := scale n
  obtain ⟨t,ht,hst,hbt,herr⟩ := rounded_inverse (scale_pos n) hb1
  let x : V := !₂[b 0,b 1,S*t]
  have hx : (localMap (truth a q) n x) 2∈inverseSize := by
    change 0+S⁻¹*(S*t)∈inverseSize
    rw [zero_add,← mul_assoc,inv_mul_cancel₀ (scale_pos n).ne',one_mul]
    exact ht
  have he : ‖x-b‖=b 2-S*t := by
    have he' : ‖x-b‖^2=(b 2-S*t)^2 := by
      rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
      change ‖b 0-b 0‖^2+‖b 1-b 1‖^2+‖S*t-b 2‖^2=_
      simp [Real.norm_eq_abs,sq_abs]
      ring
    nlinarith [norm_nonneg (x-b),sub_nonneg.mpr hbt]
  have hbR : b 2≤max 1 R := (by
    rw [← Real.norm_of_nonneg hb1]
    exact PiLp.norm_apply_le b 2 : b 2≤‖b‖).trans (hR.trans (le_max_right _ _))
  have hh : (b 2)^2≤(max 1 R)^2 := pow_le_pow_left₀ hb1 hbR 2
  have hclose : ‖x-b‖<ε := by
    rw [he]
    exact herr.trans_lt ((div_le_div_of_nonneg_right hh (scale_pos n).le).trans_lt
      ((div_lt_iff₀ (scale_pos n)).mpr (by nlinarith [(div_lt_iff₀ hε).mp hn])))
  have hxR : ‖x‖≤R+ε := by
    have h := norm_add_le (x-b) b
    rw [sub_add_cancel] at h
    linarith
  obtain ⟨ha',hq'⟩ := local_positive ha hq hns hxR
  exact ⟨x,⟨ha',hq',hx⟩,hclose⟩

def nullCone : Set V := {h | h 2=0}
theorem null_closed : IsClosed nullCone := isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const
theorem null_convex : Convex ℝ nullCone := coordinateNull_convex 2
theorem null_zero : (0:V)∈nullCone := rfl

theorem local_subset_null (a q : ℝ) (n : ℕ) : localDomain nullDomain (truth a q) n⊆nullCone := by
  intro h hh
  have hh' : (localMap (truth a q) n h) 2=0 := hh.2
  change 0+(scale n)⁻¹*h 2=0 at hh'
  rw [zero_add,mul_eq_zero] at hh'
  exact hh'.resolve_left (inv_ne_zero (scale_pos n).ne')

theorem null_recovers {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    Recovers (localDomain nullDomain (truth a q)) nullCone := by
  intro R ε hε
  filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (R/min a q))] with n hn
  intro b hb hR
  have ht : (localMap (truth a q) n b) 2=0 := by
    change 0+(scale n)⁻¹*b 2=0
    rw [show b 2=0 from hb,mul_zero,add_zero]
  obtain ⟨ha',hq'⟩ := local_positive ha hq hn hR
  exact ⟨b,⟨⟨ha',hq',Or.inl ht⟩,ht⟩,by simpa using hε⟩

include ha hq in
theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s mass domain m) :
    let I := matrixInformation (scoreMoments ha hq).posDef
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth a q) ∧
    TendstoInDistribution (rootNError m.estimate (truth a q)) atTop
      (b ∘ (J (a:=a) (q:=q) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹) := by
  let I := matrixInformation (scoreMoments ha hq).posDef
  have hCLT := score_limit ha hq s
  obtain ⟨he,hval⟩ := compare halfspace_closed halfspace_convex halfspace_zero I
    (local_subset_halfspace' a q) (domain_recovers ha hq) (boundedInProbability_of_limit hCLT)
    (local_expansions ha hq s Subset.rfl).1
    (BBinomFreeGrowingProduct.product_minimizes_local s mass (truth a q) (J (a:=a) (q:=q)) (U s)
      (truth_mem ha hq) (truth_product_positive ha hq s) m hm)
    (bounded_product ha hq s Subset.rfl (truth_mem ha hq) m hm)
  refine ⟨consistent ha hq s m hm,?_⟩
  exact limit_of_sub_tendstoInMeasure
    (hCLT.continuous_comp (argmax_lipschitz halfspace_closed halfspace_convex halfspace_zero I).continuous)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const (truth a q)).aemeasurable.const_smul (sqrt (n:ℝ))) he

theorem finite_mass_measurable (k : ℕ) :
    Measurable (fun x : (ℝ×ℝ)×ℕ ↦ UnivariateML.Discrete4BBinom.mass x.2 k x.1.1 x.1.2) := by
  apply measurable_from_prod_countable_left
  intro N
  change Measurable (fun x : ℝ×ℝ ↦ ((N.choose k:ℝ)*(∏ j∈Finset.range k,(x.1+(j:ℝ))))*
    (∏ j∈Finset.range (N-k),(x.2+(j:ℝ)))/(∏ j∈Finset.range N,(x.1+x.2+(j:ℝ))))
  have h0 : Measurable (fun x : ℝ×ℝ ↦ ∏ j∈Finset.range k,(x.1+(j:ℝ))) :=
    Finset.measurable_fun_prod _ fun j _ ↦ measurable_fst.add_const (j:ℝ)
  have h1 : Measurable (fun x : ℝ×ℝ ↦ ∏ j∈Finset.range (N-k),(x.2+(j:ℝ))) :=
    Finset.measurable_fun_prod _ fun j _ ↦ measurable_snd.add_const (j:ℝ)
  have h2 : Measurable (fun x : ℝ×ℝ ↦ ∏ j∈Finset.range N,(x.1+x.2+(j:ℝ))) :=
    Finset.measurable_fun_prod _ fun j _ ↦ (measurable_fst.add measurable_snd).add_const (j:ℝ)
  exact ((h0.const_mul (N.choose k:ℝ)).mul h1).div h2

theorem mass_measurable (k : ℕ) : Measurable (mass k) := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).measurable
  let size (p : V) := BBinomGrowingFace.size (rest p)
  have hsize : Measurable size := h2.inv.nat_floor
  have hb : Measurable (fun p : V ↦ BBinomGrowingFace.beta (rest p)) :=
    h1.mul ((measurable_of_countable (fun n : ℕ ↦ (n:ℝ))).comp hsize)
  have hf := (finite_mass_measurable k).comp ((h0.prodMk hb).prodMk hsize)
  have he : (fun p : V ↦ BNBinomNegativeBinomialFace.mass (BBinomGrowingFace.nb (p 0) (rest p)) k)=
      fun p ↦ exp (NbinomHeldProb.logMass ((1+(p 1)⁻¹)⁻¹) k (p 0)) := by
    funext p
    unfold BNBinomNegativeBinomialFace.mass
    rw [ite_eq_left (show (BBinomGrowingFace.nb (p 0) (rest p)) 2=0 from rfl)]
    rfl
  have hnb : Measurable (fun p : V ↦ BNBinomNegativeBinomialFace.mass (BBinomGrowingFace.nb (p 0) (rest p)) k) := by
    rw [he]
    have hp : Measurable (fun p : V ↦ (1+(p 1)⁻¹)⁻¹) := (measurable_const.add h1.inv).inv
    unfold NbinomHeldProb.logMass
    have hc : Measurable (fun p : V ↦ ∑ j∈Finset.range k, log (p 0+(j:ℝ))) :=
      Finset.measurable_fun_sum _ fun j _ ↦ (h0.add_const (j:ℝ)).log
    exact (((hc.add (h0.mul hp.log)).add (((measurable_const (a:=(1:ℝ))).sub hp).log.const_mul (k:ℝ))).sub_const
      (log (k.factorial:ℝ))).exp
  have hzero : MeasurableSet {p : V | p 2=0} :=
    (isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const).measurableSet
  exact hnb.ite hzero hf

theorem joint_mass_measurable : Measurable (fun x : V×ℕ ↦ mass x.2 x.1) := by
  apply measurable_from_prod_countable_left
  intro k
  exact mass_measurable k

theorem product_measurable (f : Ω→V) (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ log (productLikelihood s mass n w (f w))) P := by
  apply AEMeasurable.log
  unfold productLikelihood
  apply Finset.aemeasurable_fun_prod
  intro i _
  exact joint_mass_measurable.comp_aemeasurable (hf.prodMk (s.law i).aemeasurable)

include ha hq in
theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s mass domain m) (hf : ProductMaximizes s mass nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s mass n w (m.estimate n w))-
      log (productLikelihood s mass n w (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw := by
  let v := EuclideanSpace.basisFun (Fin 3) ℝ 2
  have hv : v≠0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 2) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hhalf : halfspace={h : V | 0≤⟪v,h⟫_ℝ} := by
    ext h
    change 0≤h 2 ↔ 0≤⟪v,h⟫_ℝ
    rw [EuclideanSpace.basisFun_inner]
  have hnull : nullCone={h : V | ⟪v,h⟫_ℝ=0} := by
    ext h
    change h 2=0 ↔ ⟪v,h⟫_ℝ=0
    rw [EuclideanSpace.basisFun_inner]
  exact BBinomFreeGrowingProduct.profile_product_lr s mass (truth a q) (U s) (scoreMoments ha hq).posDef
    (score_limit ha hq s) (truth_mem ha hq) (null_truth ha hq) (truth_product_positive ha hq s)
    halfspace_closed null_closed halfspace_convex null_convex halfspace_zero null_zero
    hv hhalf hnull (local_subset_halfspace' a q) (domain_recovers ha hq) (local_subset_null a q) (null_recovers ha hq)
    (local_expansions ha hq s Subset.rfl).1 (local_expansions ha hq s null_subset).1 m f hm hf
    (bounded_product ha hq s Subset.rfl (truth_mem ha hq) m hm)
    (bounded_product ha hq s null_subset (null_truth ha hq) f hf)
    (fun n ↦ (product_measurable s _ (m.measurable_estimate n).aemeasurable n).sub
      (product_measurable s _ (f.measurable_estimate n).aemeasurable n))

/-- Every finite positive-shape model of positive integer size is
represented by the fitted lattice, without holding shape or bounding size. -/
theorem finite_covers (N : ℕ) (hN : 0<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ p∈domain, p 0=a ∧ p 1=b/(N:ℝ) ∧ p 2=(N:ℝ)⁻¹ ∧
      ∀ k, mass k p=UnivariateML.Discrete4BBinom.mass N k a b := by
  let p : V := !₂[a,b/(N:ℝ),(N:ℝ)⁻¹]
  have hN' : 0<(N:ℝ) := by exact_mod_cast hN
  refine ⟨p,⟨ha,div_pos hb hN',Or.inr ⟨N,hN,rfl⟩⟩,rfl,rfl,rfl,?_⟩
  intro k
  unfold mass
  rw [BBinomGrowingFace.finite_mass hN (show (rest p) 1=(N:ℝ)⁻¹ from rfl)]
  change UnivariateML.Discrete4BBinom.mass N k a (b/(N:ℝ)*(N:ℝ))=_
  rw [div_mul_cancel₀ _ hN'.ne']


end
end Asymptotics.BBinomFreeGrowingFace
end
