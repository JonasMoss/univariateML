module

public import Asymptotics.Families.CMBGrowingExpansion
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.CMBGrowingFace
import all Asymptotics.Families.DiscreteGrowingSizeFace
import Mathlib.Tactic.FinCases
import Mathlib.MeasureTheory.Function.Floor

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.CMBGrowingFace
noncomputable section
open Face DiscreteGrowingSizeFace FaceHessianCommon
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem scoreMoments (ν : ℝ) (hν : 0<ν) (η : ℝ) :
    ScoreMoments (fitLaw ν hν (truth η)) (score ν hν η) (information ν hν η) := by
  refine ⟨information_posDef ν hν η,Measurable.of_discrete,score_projection_memLp ν hν η,?_,?_⟩
  · intro v
    simp only [score,inner_sub_left]
    rw [integral_sub ((stat_projection_memLp ν hν η v).integrable (by norm_num)) (integrable_const _),
      stat_mean_inner,integral_const]
    simp
  · intro v
    simp only [score,inner_sub_left]
    rw [variance_sub_const]
    exact stat_variance ν hν η v
    exact Measurable.of_discrete.aestronglyMeasurable

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable (ν : ℝ) (hν : 0<ν) (η : ℝ) (s : IIDSample P (fitLaw ν hν (truth η)))

def L (k : ℕ) (p : V) := log (mass ν hν k p)

def U := normalizedScore s (score ν hν η)
def J := op (information ν hν η)

def A (n : ℕ) (w : Ω) (h : V) :=
  if 0<productLikelihood s (mass ν hν) n w (localMap (truth η) n h) then
    contrast s (L ν hν) (truth η) n w h
  else max 1 (criterion (J ν hν η) (U ν hν η s n w) h)

theorem product_positive_iff (n : ℕ) (w : Ω) (p : V) :
    0<productLikelihood s (mass ν hν) n w p ↔ ∀ i∈Finset.range n,0<mass ν hν (s.obs i w) p := by
  unfold productLikelihood
  constructor
  · intro h i hi
    by_contra! hn
    have hz : mass ν hν (s.obs i w) p=0 := le_antisymm hn (mass_nonneg ν hν _ _)
    rw [Finset.prod_eq_zero hi hz] at h
    exact lt_irrefl _ h
  · exact Finset.prod_pos

theorem log_product_eq (n : ℕ) (w : Ω) (p : V) (hp : 0<productLikelihood s (mass ν hν) n w p) :
    log (productLikelihood s (mass ν hν) n w p)=sampleLogLikelihood s (L ν hν) n w p := by
  unfold productLikelihood sampleLogLikelihood L
  exact log_prod (fun i hi ↦ ((product_positive_iff ν hν η s n w p).mp hp i hi).ne')

theorem truth_product_positive (n : ℕ) (w : Ω) :
    0<productLikelihood s (mass ν hν) n w (truth η) :=
  (product_positive_iff ν hν η s n w _).mpr fun i _ ↦ truth_positive ν hν η _

theorem A_zero (n : ℕ) (w : Ω) : A ν hν η s n w 0=0 := by
  unfold A
  rw [if_pos (by simpa using truth_product_positive ν hν η s n w)]
  simp [contrast]

theorem log_difference {p : V} (hp : p∈latticeDomain) (k : ℕ)
    (hk : 0<mass ν hν k p) :
    L ν hν k p-L ν hν k (truth η) =
      (p 0-η)*(k:ℝ)+fallLog ν (p 1) k-(log (Z ν p)-log (Z ν (truth η))) := by
  have ht := lattice_nonneg hp
  have ha : admissibleCount (p 1) k := by
    by_contra h
    rw [mass_cutWeight ν hν hp,cutWeight,if_neg h,zero_div] at hk
    exact lt_irrefl _ hk
  have hz := Z_pos hν ht
  have hz0 := Z_pos hν (p:=truth η) (by change (0:ℝ)≤0; exact le_rfl)
  rw [L,mass_cutWeight ν hν hp,cutWeight,if_pos ha]
  unfold UnivariateML.CMP.weight
  rw [log_div (mul_ne_zero (exp_ne_zero _) (exp_ne_zero _)) hz.ne',log_mul (exp_ne_zero _) (exp_ne_zero _),log_exp,log_exp]
  rw [L,truth_mass,CMPAtoms.cellMass,← Z_truth]
  unfold UnivariateML.CMP.weight
  rw [log_div (exp_ne_zero _) hz0.ne',log_exp]
  ring

theorem mass_positive_of_small {p : V} (hp : p∈latticeDomain) (k : ℕ) (hk : p 1*(k:ℝ)≤1/2) :
    0<mass ν hν k p := by
  have ht := lattice_nonneg hp
  rw [mass_cutWeight ν hν hp,cutWeight,if_pos (admissible_small ht k hk)]
  exact div_pos (mul_pos (exp_pos _) (exp_pos _)) (Z_pos hν ht)

theorem local_displacement (n : ℕ) (h : V) :
    ‖(scale n)⁻¹ • h‖=‖h‖/scale n := by
  rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le)]
  ring

theorem local_inverse (n : ℕ) (h : V) :
    (localMap (truth η) n h) 1=(scale n)⁻¹*h 1 := by
  simp [truth,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]

theorem contrast_identity (n : ℕ) (hn : 0<n) (w : Ω) (h : V)
    (hh : localMap (truth η) n h∈latticeDomain)
    (hpos : 0<productLikelihood s (mass ν hν) n w (localMap (truth η) n h)) :
    A ν hν η s n w h-criterion (J ν hν η) (U ν hν η s n w) h =
      (n:ℝ)*(log (Z ν (truth η+((scale n)⁻¹ • h)))-log (Z ν (truth η))-
        ⟪mean ν hν η,(scale n)⁻¹ • h⟫_ℝ-
        ⟪J ν hν η ((scale n)⁻¹ • h),(scale n)⁻¹ • h⟫_ℝ/2+
        ν*(((scale n)⁻¹ • h : V) 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2) +
      (n:ℝ)*ν*(((scale n)⁻¹ • h : V) 1)^2*
        (empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η)))/2 -
      ∑ i∈Finset.range n,(fallLog ν ((scale n)⁻¹*h 1) (s.obs i w)-
        approxFall ν ((scale n)⁻¹*h 1) (s.obs i w)) := by
  let v : V := (scale n)⁻¹ • h
  let p := truth η+v
  have he (i : ℕ) (hi : i∈Finset.range n) :
      L ν hν (s.obs i w) p-L ν hν (s.obs i w) (truth η) =
        ⟪statistic ν (s.obs i w),v⟫_ℝ-secondTerm ν (s.obs i w) v-
        (log (Z ν p)-log (Z ν (truth η)))+
        (fallLog ν (v 1) (s.obs i w)-approxFall ν (v 1) (s.obs i w)) := by
    have hi' := (product_positive_iff ν hν η s n w p).mp hpos i hi
    have hp : p∈latticeDomain := hh
    rw [log_difference ν hν η hp _ hi',stat_eq]
    unfold p approxFall secondTerm
    simp only [PiLp.add_apply]
    change (η+v 0-η)*(s.obs i w:ℝ)+fallLog ν (0+v 1) (s.obs i w)-
      (log (Z ν (truth η+v))-log (Z ν (truth η)))=_
    rw [zero_add]
    ring
  have hs : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have hnR : (n:ℝ)≠0 := by positivity
  have hsc := (scale_pos n).ne'
  unfold A
  rw [if_pos hpos]
  unfold contrast criterion U normalizedScore
  rw [← scale_eq hn]
  unfold sampleLogLikelihood
  rw [← Finset.sum_sub_distrib]
  have hsum : (∑ i∈Finset.range n,(L ν hν (s.obs i w) (truth η)-L ν hν (s.obs i w) (localMap (truth η) n h))) =
      ∑ i∈Finset.range n,-(⟪statistic ν (s.obs i w),v⟫_ℝ-secondTerm ν (s.obs i w) v-
        (log (Z ν p)-log (Z ν (truth η)))+
        (fallLog ν (v 1) (s.obs i w)-approxFall ν (v 1) (s.obs i w))) := by
    apply Finset.sum_congr rfl
    intro i hi
    have hh := he i hi
    change L ν hν (s.obs i w) (truth η)-L ν hν (s.obs i w) p=_
    linarith
  rw [hsum]
  simp only [Finset.sum_neg_distrib,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,score,inner_sub_left,sum_inner,
    secondTerm,← Finset.mul_sum,← Finset.sum_div,empiricalMean,smul_eq_mul]
  simp only [v,p,PiLp.smul_apply,smul_eq_mul,real_inner_smul_left,real_inner_smul_right,map_smul]
  simp only [inner_sub_left,sum_inner,← Nat.cast_smul_eq_nsmul ℝ,real_inner_smul_left,← Finset.mul_sum]
  field_simp
  ring_nf
  rw [hs]
  ring

def countFourth (k : ℕ) : ℝ := ((k:ℝ)+1)^4

theorem empiricalMean_measurable (f : ℕ→ℝ) (n : ℕ) :
    AEMeasurable (empiricalMean s f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ Measurable.of_discrete.comp_aemeasurable
    (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹

theorem joint_event {ε : ℝ} (hε : 0<ε) :
    ∃ B : ℝ, 0<B ∧ ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧
        |empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η))|≤ε ∧
        empiricalMean s countFourth n w≤B := by
  let a := ∫ k,jSq k ∂fitLaw ν hν (truth η)
  let b := ∫ k,countFourth k ∂fitLaw ν hν (truth η)
  let B := b+1
  have hB : 0<B := by
    have hb : 0≤b := integral_nonneg fun k ↦ by unfold countFourth; positivity
    dsimp [B]; linarith
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ |empiricalMean s jSq n w-a|≤ε ∧
    empiricalMean s countFourth n w≤B}
  refine ⟨B,hB,G,?_,fun n w hw ↦ hw⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · simp only [G,hn,true_and]
      exact (nullMeasurableSet_le (by simpa [Real.norm_eq_abs] using ((empiricalMean_measurable ν hν η s jSq n).sub_const a).norm) aemeasurable_const).inter
        (nullMeasurableSet_le (empiricalMean_measurable ν hν η s countFourth n) aemeasurable_const)
    · simp [G,hn]
  · filter_upwards [s.empiricalMean_tendsto_ae Measurable.of_discrete (jSq_integrable ν hν η),
      s.empiricalMean_tendsto_ae (f:=countFourth) Measurable.of_discrete (truth_power_integrable ν hν η 4)]
      with w ha hb
    filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp ha _ hε,
      hb.eventually (Iio_mem_nhds (show b<B by dsimp [B]; linarith))]
      with n hn hna hnb
    exact ⟨hn,(by simpa [Real.dist_eq] using hna.le),hnb.le⟩

theorem sum_fourth_bound {n : ℕ} (hn : 0<n) (w : Ω) {B : ℝ}
    (hB : empiricalMean s countFourth n w≤B) :
    ∑ i∈Finset.range n,countFourth (s.obs i w)≤(n:ℝ)*B := by
  unfold empiricalMean at hB
  rw [smul_eq_mul,← div_eq_inv_mul] at hB
  exact (div_le_iff₀ (by positivity : 0<(n:ℝ))).mp hB |>.trans_eq (mul_comm _ _)

theorem small_counts {n : ℕ} (hn : 0<n) (w : Ω) {B R : ℝ} (hB0 : 0<B) (hR : 0<R)
    (hB : empiricalMean s countFourth n w≤B) (hnlarge : 16*R^4*B<(n:ℝ))
    {h : V} (hh : localMap (truth η) n h∈latticeDomain) (hRh : ‖h‖≤R) :
    ∀ i∈Finset.range n,(localMap (truth η) n h) 1*(s.obs i w:ℝ)≤1/2 := by
  have hs := scale_pos n
  have hs2 : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have ht : 0≤(localMap (truth η) n h) 1 := lattice_nonneg hh
  have htR : (localMap (truth η) n h) 1≤R/scale n := by
    rw [local_inverse,← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right ((le_abs_self _).trans ((PiLp.norm_apply_le h 1).trans hRh)) hs.le
  intro i hi
  let k : ℝ := s.obs i w
  have hk : 0≤k := Nat.cast_nonneg _
  have hk4 : k^4≤(n:ℝ)*B := by
    calc
      _ ≤ (k+1)^4 := pow_le_pow_left₀ hk (by linarith) 4
      _ ≤ ∑ j∈Finset.range n,countFourth (s.obs j w) :=
        Finset.single_le_sum (f:=fun j ↦ countFourth (s.obs j w)) (fun j _ ↦ by unfold countFourth; positivity) hi
      _ ≤ _ := sum_fourth_bound ν hν η s hn w hB
  have hkr : R*k≤scale n/2 := by
    by_contra! hbad
    have h4 := pow_lt_pow_left₀ hbad (by positivity : 0≤scale n/2) (by norm_num : 4≠0)
    have hsc4 : scale n^4=(n:ℝ)^2 := by rw [show (4:ℕ)=2*2 by norm_num,pow_mul,hs2]
    rw [div_pow,hsc4,mul_pow] at h4
    have hb := mul_le_mul_of_nonneg_left hk4 (show 0≤R^4 by positivity)
    have hlarge := mul_lt_mul_of_pos_right hnlarge (show 0<(n:ℝ) by positivity)
    nlinarith
  have he : R/scale n*k≤1/2 := by
    rw [div_mul_eq_mul_div]
    exact (div_le_iff₀ hs).mpr (by linarith)
  exact (mul_le_mul_of_nonneg_right htR hk).trans he

theorem relative_lower_bound {r C ε : ℝ} (hr : 0<r) (hC : 0≤C) (hε : 0≤ε)
    (hpart : ∀ v : V, 0≤v 1 → ‖v‖≤r →
      |log (Z ν (truth η+v))-log (Z ν (truth η))-⟪mean ν hν η,v⟫_ℝ-
        ⟪J ν hν η v,v⟫_ℝ/2+
        ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2|≤C*‖v‖^3)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hmean : |empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η))|≤ε)
    {h : V} (hh : localMap (truth η) n h∈latticeDomain) (hsmall : ‖h‖≤scale n*r) :
    criterion (J ν hν η) (U ν hν η s n w) h-A ν hν η s n w h≤(C*r+ν*ε/2)*‖h‖^2 := by
  let v : V := (scale n)⁻¹ • h
  have hs := scale_pos n
  have hs2 : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have hv : 0≤v 1 := by simpa [truth,v,local_inverse,PiLp.smul_apply,smul_eq_mul] using (show 0≤(localMap (truth η) n h) 1 from lattice_nonneg hh)
  have hvn : ‖v‖=‖h‖/scale n := local_displacement n h
  have hvr : ‖v‖≤r := by rw [hvn]; exact (div_le_iff₀ hs).mpr (by linarith [hsmall])
  have hnorm : (n:ℝ)*‖v‖^2=‖h‖^2 := by rw [hvn,div_pow,hs2]; field_simp
  by_cases hp : 0<productLikelihood s (mass ν hν) n w (localMap (truth η) n h)
  · have hid := contrast_identity ν hν η s n hn w h hh hp
    have hP := hpart v hv hvr
    have hP' := (neg_le_abs _).trans hP
    have hP'' := mul_le_mul_of_nonneg_left hP' (Nat.cast_nonneg (α:=ℝ) n)
    have hc : (n:ℝ)*(C*‖v‖^3)≤C*r*‖h‖^2 := by
      calc
        _ = C*‖v‖*((n:ℝ)*‖v‖^2) := by ring
        _ ≤ _ := by rw [hnorm]; gcongr
    have ht : (v 1)^2≤‖v‖^2 := by
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) (PiLp.norm_apply_le v 1) 2
    have hmean' : -(empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η)))≤ε :=
      (neg_le_abs _).trans hmean
    have hmean'' : (n:ℝ)*ν*(v 1)^2* (-(empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η))))/2
        ≤ν*ε/2*‖h‖^2 := by
      calc
        _ ≤ (n:ℝ)*ν*(v 1)^2*ε/2 := by gcongr
        _ ≤ (n:ℝ)*ν*‖v‖^2*ε/2 := by gcongr
        _ = _ := by rw [← hnorm]; ring
    have hsum : ∑ i∈Finset.range n,(fallLog ν ((scale n)⁻¹*h 1) (s.obs i w)-
        approxFall ν ((scale n)⁻¹*h 1) (s.obs i w))≤0 := by
      apply Finset.sum_nonpos
      intro i hi
      have hpos := (product_positive_iff ν hν η s n w _).mp hp i hi
      have ha : admissibleCount ((scale n)⁻¹*h 1) (s.obs i w) := by
        by_contra he
        rw [mass_cutWeight ν hν hh,cutWeight,local_inverse,if_neg he,zero_div] at hpos
        exact lt_irrefl _ hpos
      exact sub_nonpos.mpr (fallLog_upper hν.le (mul_nonneg (inv_nonneg.mpr hs.le) (local_subset_halfspace (p:=truth η) rfl n hh)) ha)
    change A ν hν η s n w h-criterion (J ν hν η) (U ν hν η s n w) h =
      (n:ℝ)*(log (Z ν (truth η+v))-log (Z ν (truth η))-⟪mean ν hν η,v⟫_ℝ-
        ⟪J ν hν η v,v⟫_ℝ/2+ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2) +
      (n:ℝ)*ν*(v 1)^2*(empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η)))/2 -
      _ at hid
    linarith only [hid,hP''.trans hc,hmean'',hsum]
  · unfold A
    rw [if_neg hp]
    have hx := le_max_right 1 (criterion (J ν hν η) (U ν hν η s n w) h)
    have hpos : 0≤(C*r+ν*ε/2)*‖h‖^2 := by positivity
    linarith

theorem absolute_bound {r C ε B R : ℝ} (hr : 0<r) (hC : 0≤C) (hε : 0≤ε) (hB : 0<B) (hR : 0<R)
    (hpart : ∀ v : V, 0≤v 1 → ‖v‖≤r →
      |log (Z ν (truth η+v))-log (Z ν (truth η))-⟪mean ν hν η,v⟫_ℝ-
        ⟪J ν hν η v,v⟫_ℝ/2+
        ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2|≤C*‖v‖^3)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hmean : |empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η))|≤ε)
    (hfour : empiricalMean s countFourth n w≤B)
    (hnlarge : 16*R^4*B<(n:ℝ))
    {h : V} (hh : localMap (truth η) n h∈latticeDomain) (hsmall : ‖h‖≤scale n*r) (hRh : ‖h‖≤R) :
    |A ν hν η s n w h-criterion (J ν hν η) (U ν hν η s n w) h|≤
      (C+2*ν*B)*R^3/scale n+ν*ε/2*R^2 := by
  let v : V := (scale n)⁻¹ • h
  have hs := scale_pos n
  have hs2 : scale n^2=n := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have hv : 0≤v 1 := by simpa [truth,v,PiLp.smul_apply,smul_eq_mul] using lattice_nonneg hh
  have hvn := local_displacement n h
  have hvr : ‖v‖≤r := by rw [hvn]; exact (div_le_iff₀ hs).mpr (by linarith [hsmall])
  have hnorm : (n:ℝ)*‖v‖^2=‖h‖^2 := by rw [hvn,div_pow,hs2]; field_simp
  have hnorm3 : (n:ℝ)*‖v‖^3=‖h‖^3/scale n := by
    calc
      _ = ((n:ℝ)*‖v‖^2)*‖v‖ := by ring
      _ = _ := by rw [hnorm,hvn]; ring
  have ht : (v 1)^2≤‖v‖^2 := by
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) (PiLp.norm_apply_le v 1) 2
  have htv : v 1≤‖v‖ := (le_abs_self _).trans (PiLp.norm_apply_le v 1)
  have hcounts := small_counts ν hν η s hn w hB hR hfour hnlarge hh hRh
  have hp : 0<productLikelihood s (mass ν hν) n w (localMap (truth η) n h) :=
    (product_positive_iff ν hν η s n w _).mpr fun i hi ↦
      mass_positive_of_small ν hν hh _ (hcounts i hi)
  have hid := contrast_identity ν hν η s n hn w h hh hp
  let a := log (Z ν (truth η+v))-log (Z ν (truth η))-⟪mean ν hν η,v⟫_ℝ-
        ⟪J ν hν η v,v⟫_ℝ/2+ν*(v 1)^2*(∫ k,jSq k ∂fitLaw ν hν (truth η))/2
  let b := empiricalMean s jSq n w-(∫ k,jSq k ∂fitLaw ν hν (truth η))
  let e (i : ℕ) := fallLog ν (v 1) (s.obs i w)-approxFall ν (v 1) (s.obs i w)
  change A ν hν η s n w h-criterion (J ν hν η) (U ν hν η s n w) h =
    (n:ℝ)*a+(n:ℝ)*ν*(v 1)^2*b/2-∑ i∈Finset.range n,e i at hid
  have ha : |(n:ℝ)*a|≤C*R^3/scale n := by
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg _)]
    calc
      _ ≤ (n:ℝ)*(C*‖v‖^3) := mul_le_mul_of_nonneg_left (hpart v hv hvr) (Nat.cast_nonneg _)
      _ = C*(‖h‖^3/scale n) := by rw [← hnorm3]; ring
      _ ≤ _ := by rw [← mul_div_assoc]; gcongr
  have hb : |(n:ℝ)*ν*(v 1)^2*b/2|≤ν*ε/2*R^2 := by
    rw [abs_div,abs_mul,abs_of_nonneg (by positivity : 0≤(n:ℝ)*ν*(v 1)^2),abs_of_pos (by norm_num : 0<(2:ℝ))]
    calc
      _ ≤ (n:ℝ)*ν*‖v‖^2*ε/2 := by gcongr
      _ = ν*ε/2*‖h‖^2 := by rw [← hnorm]; ring
      _ ≤ _ := by gcongr
  have he : |∑ i∈Finset.range n,e i|≤2*ν*B*R^3/scale n := by
    calc
      _ ≤ ∑ i∈Finset.range n,|e i| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ i∈Finset.range n,2*ν*countFourth (s.obs i w)*‖v‖^3 := by
        apply Finset.sum_le_sum
        intro i hi
        have hk : v 1*(s.obs i w:ℝ)≤1/2 := by simpa [truth,v,local_inverse,PiLp.smul_apply,smul_eq_mul] using hcounts i hi
        apply (fallLog_remainder hν.le hv _ hk).trans
        unfold countFourth
        gcongr
        <;> linarith
      _ = 2*ν*‖v‖^3*(∑ i∈Finset.range n,countFourth (s.obs i w)) := by
        simp only [← Finset.mul_sum,← Finset.sum_mul]; ring
      _ ≤ 2*ν*‖v‖^3*((n:ℝ)*B) := mul_le_mul_of_nonneg_left (sum_fourth_bound ν hν η s hn w hfour) (by positivity)
      _ = 2*ν*B*(‖h‖^3/scale n) := by rw [← hnorm3]; ring
      _ ≤ _ := by rw [← mul_div_assoc]; gcongr
  rw [hid]
  exact ((abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)).trans
    ((add_le_add (add_le_add ha hb) he).trans (by ring_nf; exact le_rfl))

theorem scale_tendsto : Tendsto scale atTop atTop := by
  refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact (scale_eq hn).symm

theorem uniform_expansion {D : Set V} (hD : D⊆latticeDomain) :
    UniformExpansion P (localDomain D (truth η)) (A ν hν η s) (J ν hν η) (U ν hν η s) := by
  obtain ⟨r,C,hr,hr1,hC,hpart⟩ := log_partition_remainder ν hν η
  intro R δ hδ
  let R' := max 1 R
  have hR : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
  let ε := δ/(2*ν*R'^2)
  have hε : 0<ε := by positivity
  obtain ⟨B,hB,G,hG,hgood⟩ := joint_event ν hν η s hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG (Eventually.of_forall fun _ ↦ zero_le)
  filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (max (R'/r) (4*(C+2*ν*B)*R'^3/δ))),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (16*R'^4*B))]
    with n hnscale hnlarge
  apply measure_mono
  rintro w ⟨h,hh,hRh,hbad⟩ hw
  obtain ⟨hn,hm,hfour⟩ := hgood n w hw
  have hRh' : ‖h‖≤R' := hRh.trans (le_max_right _ _)
  have hsmall : ‖h‖≤scale n*r := hRh'.trans ((div_lt_iff₀ hr).mp ((le_max_left _ _).trans_lt hnscale)).le
  have hb := absolute_bound ν hν η s hr hC hε.le hB hR hpart hn w hm hfour hnlarge (hD hh) hsmall hRh'
  have he : ν*ε/2*R'^2=δ/4 := by dsimp [ε]; field_simp <;> norm_num
  have hc : (C+2*ν*B)*R'^3/scale n<δ/4 := by
    apply (div_lt_iff₀ (scale_pos n)).mpr
    have hl := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hnscale)
    linarith
  linarith [hbad.trans hb]

def LowerExpansion (D : Set V) (κ : ℝ) : Prop :=
  ∃ r>0, Tendsto (fun n ↦ P {w | ∃ h∈localDomain D (truth η) n, 0<‖h‖ ∧
    ‖h‖≤scale n*r ∧ κ/4*‖h‖^2≤criterion (J ν hν η) (U ν hν η s n w) h-A ν hν η s n w h}) atTop (𝓝 0)

theorem lower_expansion {D : Set V} (hD : D⊆latticeDomain) {κ : ℝ} (hκ : 0<κ) :
    LowerExpansion ν hν η s D κ := by
  obtain ⟨r,C,hr,hr1,hC,hpart⟩ := log_partition_remainder ν hν η
  let ρ := min r (κ/(16*(C+1)))
  have hρ : 0<ρ := lt_min hr (by positivity)
  let ε := κ/(8*ν)
  have hε : 0<ε := by positivity
  obtain ⟨B,hB,G,hG,hgood⟩ := joint_event ν hν η s hε
  refine ⟨ρ,hρ,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG (Eventually.of_forall fun _ ↦ zero_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
  obtain ⟨_,hm,_⟩ := hgood n w hw
  have hb := relative_lower_bound ν hν η s hρ hC hε.le
    (fun v hv hvr ↦ hpart v hv (hvr.trans (min_le_left _ _))) hn w hm (hD hh) hsmall
  have h1 : C*ρ≤κ/16 := by
    have hl := (le_div_iff₀ (show 0<16*(C+1) by positivity)).mp (show ρ≤κ/(16*(C+1)) from min_le_right _ _)
    nlinarith
  have h2 : ν*ε/2=κ/16 := by dsimp [ε]; field_simp <;> norm_num
  have hc : C*ρ+ν*ε/2<κ/4 := by linarith
  exact (not_lt_of_ge (hbad.trans hb)) (mul_lt_mul_of_pos_right hc (sq_pos_of_pos hpos))

theorem localMap_root {n : ℕ} (hn : 0<n) (m : EstimatorSequence Ω V) (w : Ω) :
    localMap (truth η) n (rootNError m.estimate (truth η) n w)=m.estimate n w := by
  rw [localMap_apply,rootNError,← scale_eq hn,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',
    one_smul,add_comm,sub_add_cancel]

theorem minimizes_product_local {D : Set V} (hp : truth η∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s (mass ν hν) D m) :
    Tendsto (fun n ↦ P {w | ¬(rootNError m.estimate (truth η) n w∈localDomain D (truth η) n ∧
       IsMinOn (A ν hν η s n w) (localDomain D (truth η) n) (rootNError m.estimate (truth η) n w))})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ zero_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw
  change ¬(rootNError m.estimate (truth η) n w∈localDomain D (truth η) n ∧
    IsMinOn (A ν hν η s n w) (localDomain D (truth η) n) (rootNError m.estimate (truth η) n w)) at hw
  change ¬(m.estimate n w∈D ∧ IsMaxOn (productLikelihood s (mass ν hν) n w) D (m.estimate n w))
  contrapose! hw
  let x := rootNError m.estimate (truth η) n w
  have he := localMap_root η hn m w
  have hpos : 0<productLikelihood s (mass ν hν) n w (m.estimate n w) :=
    (truth_product_positive ν hν η s n w).trans_le (hw.2 hp)
  have hx : x∈localDomain D (truth η) n := by
    change localMap (truth η) n x∈D
    rw [he]; exact hw.1
  have hxA : A ν hν η s n w x =
      log (productLikelihood s (mass ν hν) n w (truth η))-
      log (productLikelihood s (mass ν hν) n w (m.estimate n w)) := by
    unfold A
    rw [if_pos (by rwa [he]),contrast,he,log_product_eq ν hν η s n w _ hpos,
      log_product_eq ν hν η s n w _ (truth_product_positive ν hν η s n w)]
  refine ⟨hx,?_⟩
  intro y hy
  have hyD : localMap (truth η) n y∈D := hy
  change A ν hν η s n w x≤A ν hν η s n w y
  rw [hxA]
  by_cases hypos : 0<productLikelihood s (mass ν hν) n w (localMap (truth η) n y)
  · unfold A
    rw [if_pos hypos,contrast,← log_product_eq ν hν η s n w _ hypos,
      ← log_product_eq ν hν η s n w _ (truth_product_positive ν hν η s n w)]
    exact sub_le_sub_left (log_le_log hypos (hw.2 hyD)) _
  · unfold A
    rw [if_neg hypos]
    have hz := log_le_log (truth_product_positive ν hν η s n w) (hw.2 hp)
    have h1 := le_max_left 1 (criterion (J ν hν η) (U ν hν η s n w) y)
    linarith

theorem consistent_restricted {D : Set V} (hD : D⊆latticeDomain) (hp : truth η∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s (mass ν hν) D m) :
    Consistent P m.estimate (truth η) :=
  product_consistent_of_mass_recovery hp (truth_positive ν hν η) (fun _ ↦ rfl)
    (truth_integrable ν hν η) (fun p _ ↦ ⟨fun k ↦ mass_nonneg ν hν k p,normalized ν hν p⟩)
    (Finset.range 3) (fun _ hε ↦ by
      obtain ⟨δ,hδ,h⟩ := mass_separation ν hν η hε
      exact ⟨δ,hδ,fun p hp ↦ h p (hD hp)⟩) s m hm

theorem bounded_product {D : Set V} (hD : D⊆latticeDomain) (hp : truth η∈D)
    (m : EstimatorSequence Ω V) (hmax : ProductMaximizes s (mass ν hν) D m) :
    BoundedInProbability P (rootNError m.estimate (truth η)) := by
  let H := matrixInformation (information_posDef ν hν η)
  have hU : BoundedInProbability P (U ν hν η s) :=
    boundedInProbability_of_limit (score_clt (p:=truth η) (g:=fun k _ ↦ score ν hν η k) (scoreMoments ν hν η) s)
  have hexp := lower_expansion ν hν η s hD H.positive
  have hcons := consistent_restricted ν hν η s hD hp m hmax
  intro δ hδ
  have hquarter : 0 < δ / 4 := ENNReal.div_pos_iff.mpr ⟨hδ.ne', by simp⟩
  obtain ⟨S, hS, hu⟩ := hU (δ / 4) hquarter
  obtain ⟨r, hr, he⟩ := hexp
  let R := 4 * S / H.curvature
  let A := A ν hν η s
  let B := localDomain D (truth η)
  let M := rootNError m.estimate (truth η)
  refine ⟨R, div_nonneg (by positivity) H.positive.le, ?_⟩
  have hc := (tendstoInMeasure_iff_norm.mp hcons) r hr
  filter_upwards [hu, he.eventually (Iio_mem_nhds hquarter),
    hc.eventually (Iio_mem_nhds hquarter),
    (minimizes_product_local ν hν η s hp m hmax).eventually (Iio_mem_nhds hquarter),
    eventually_gt_atTop (0 : ℕ)] with n hnU hnE hnC hnM hn
  let S₁ := {ω | S < ‖U ν hν η s n ω‖}
  let S₂ := {ω | ∃ h ∈ B n, 0 < ‖h‖ ∧ ‖h‖ ≤ scale n * r ∧
    H.curvature / 4 * ‖h‖ ^ 2 ≤ criterion (J ν hν η) (U ν hν η s n ω) h - A n ω h}
  let S₃ := {ω | r ≤ ‖m.estimate n ω - truth η‖}
  let S₄ := {ω | ¬ (M n ω ∈ B n ∧ IsMinOn (A n ω) (B n) (M n ω))}
  have hs : {ω | R < ‖M n ω‖} ⊆ S₁ ∪ S₂ ∪ S₃ ∪ S₄ := by
    intro ω hw
    by_contra hh
    simp only [mem_union, not_or] at hh
    let x := M n ω
    have hx : R < ‖x‖ := hw
    have hxpos : 0 < ‖x‖ := (div_nonneg (by positivity) H.positive.le).trans_lt hx
    have hxsmall : ‖x‖ ≤ scale n * r := by
      change ‖Real.sqrt (n : ℝ) • (m.estimate n ω - truth η)‖ ≤ _
      rw [norm_smul, ← scale_eq hn, Real.norm_of_nonneg (scale_pos n).le]
      exact mul_le_mul_of_nonneg_left (le_of_lt (not_le.mp hh.1.2)) (scale_pos n).le
    have hmin := not_not.mp hh.2
    have hAx : A n ω x ≤ 0 :=
      (hmin.2 (zero_mem_local D (truth η) hp n)).trans (A_zero ν hν η s n ω).le
    have herror := lt_of_not_ge (fun h ↦ hh.1.1.2 ⟨x, hmin.1, hxpos, hxsmall, h⟩)
    have hlin := (real_inner_le_norm (U ν hν η s n ω) x).trans
      (mul_le_mul_of_nonneg_right (le_of_not_gt hh.1.1.1) (norm_nonneg _))
    have hq := H.lower x
    have hhx := mul_lt_mul_of_pos_right ((div_lt_iff₀ H.positive).mp hx) hxpos
    have hhx' : 4 * (S * ‖x‖) < H.curvature * ‖x‖ ^ 2 := by nlinarith only [hhx]
    unfold criterion J at herror
    linarith
  calc
    _ ≤ P (S₁ ∪ S₂ ∪ S₃ ∪ S₄) := measure_mono hs
    _ ≤ P S₁ + P S₂ + P S₃ + P S₄ :=
      (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ < δ := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnU hnE) hnC) hnM
      have eq : δ / 4 + δ / 4 + δ / 4 + δ / 4 = δ := by
        calc
          _ = (δ / 4) * 4 := by ring
          _ = δ := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact eq ▸ ht

def nullDomain : Set V := {p | p 1=0}

theorem null_subset : nullDomain⊆latticeDomain := fun _ hp ↦ Or.inl hp
theorem null_closed : IsClosed nullDomain :=
  isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const
theorem null_convex : Convex ℝ nullDomain := FaceHessianCommon.coordinateNull_convex 1
theorem null_zero : (0:V)∈nullDomain := rfl
theorem null_local (n : ℕ) : localDomain nullDomain (truth η) n=nullDomain := by
  ext h
  change (localMap (truth η) n h) 1=0 ↔ h 1=0
  rw [local_inverse,mul_eq_zero]
  simp [(scale_pos n).ne']

theorem null_recovers : Recovers (localDomain nullDomain (truth η)) nullDomain := by
  intro R ε hε
  filter_upwards [] with n
  intro b hb _
  exact ⟨b,by rw [null_local]; exact hb,by simpa using hε⟩

theorem full_compare (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m) :
    let I := matrixInformation (information_posDef ν hν η)
    let b := argmax halfspace_closed halfspace_zero I
    TendstoInDistribution (rootNError m.estimate (truth η)) atTop
      (b ∘ (J ν hν η : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information ν hν η)⁻¹) ∧
    TendstoInMeasure P (fun n w ↦ A ν hν η s n w (rootNError m.estimate (truth η) n w)-
      criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))) atTop (fun _ ↦ 0) := by
  let I := matrixInformation (information_posDef ν hν η)
  exact lattice_local_limit (p:=truth η) rfl I
    (score_clt (p:=truth η) (g:=fun k _ ↦ score ν hν η k) (scoreMoments ν hν η) s)
    (uniform_expansion ν hν η s Subset.rfl)
    (minimizes_product_local ν hν η s (Or.inl rfl) m hm)
    (bounded_product ν hν η s Subset.rfl (Or.inl rfl) m hm)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const (truth η)).aemeasurable.const_smul (Real.sqrt (n:ℝ)))

theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m) :
    let I := matrixInformation (information_posDef ν hν η)
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth η) ∧
    TendstoInDistribution (rootNError m.estimate (truth η)) atTop
      (b ∘ (J ν hν η : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information ν hν η)⁻¹) :=
  ⟨consistent ν hν η s m hm,(full_compare ν hν η s m hm).1⟩

theorem null_compare (f : EstimatorSequence Ω V)
    (hf : ProductMaximizes s (mass ν hν) nullDomain f) :
    let I := matrixInformation (information_posDef ν hν η)
    let c := argmax null_closed null_zero I
    TendstoInMeasure P (fun n w ↦ A ν hν η s n w (rootNError f.estimate (truth η) n w)-
      criterion (J ν hν η) (U ν hν η s n w) (c (U ν hν η s n w))) atTop (fun _ ↦ 0) := by
  let I := matrixInformation (information_posDef ν hν η)
  exact (compare null_closed null_convex null_zero I (fun n ↦ by rw [null_local])
    (null_recovers η)
    (boundedInProbability_of_limit (score_clt (p:=truth η) (g:=fun k _ ↦ score ν hν η k) (scoreMoments ν hν η) s))
    (uniform_expansion ν hν η s null_subset)
    (minimizes_product_local ν hν η s (show truth η∈nullDomain from rfl) f hf)
    (bounded_product ν hν η s null_subset rfl f hf)).2

theorem mass_measurable (k : ℕ) : Measurable (mass ν hν k) := by
  let g : ℝ×ℕ→ℝ := fun x ↦ (CMBAtoms.lawNat x.2 x.1 ν).real {k}
  have hg : Measurable g := by
    apply measurable_from_prod_countable_left
    intro N
    by_cases hk : k≤N
    · let i : Fin (N+1) := ⟨k,by omega⟩
      have he : (fun x : ℝ ↦ g (x,N))=fun x ↦ CMBAtoms.cellMass N x ν i := by
        funext x
        exact CMBAtoms.lawNat_mass N x ν i
      rw [he]
      exact (CMBAtoms.cellMass_continuous N ν i).measurable
    · have he : (fun x : ℝ ↦ g (x,N))=fun _ ↦ 0 := by
        funext x
        exact CMBAtoms.lawNat_mass_zero (lt_of_not_ge hk) x ν
      rw [he]
      exact measurable_const
  have hsize : Measurable size := ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).measurable.inv).nat_floor
  have hrate : Measurable (naturalRate ν) := by
    unfold naturalRate
    exact (PiLp.continuous_apply 2 _ 0).measurable.sub
      (((measurable_of_countable (fun n : ℕ ↦ log (n:ℝ))).comp hsize).const_mul ν)
  have hcmp : Measurable (fun p : V ↦ CMPAtoms.cellMass (p 0) ν k) := by
    apply Continuous.measurable
    apply continuous_iff_continuousAt.mpr
    intro p
    exact (CMPAtoms.cellMass_continuousAt (η:=p 0) hν k).comp (f:=fun z : V ↦ (z 0,ν)) (show ContinuousAt (fun z : V ↦ (z 0,ν)) p by fun_prop)
  have hzero : MeasurableSet {p : V | p 1=0} := null_closed.measurableSet
  have he : mass ν hν k=fun p ↦ if p 1=0 then CMPAtoms.cellMass (p 0) ν k else g (naturalRate ν p,size p) := by
    funext p
    unfold mass fitLaw
    split
    · exact CMPAtoms.law_mass _ _ _ _
    · rfl
  rw [he]
  exact hcmp.ite hzero (hg.comp (hrate.prodMk hsize))

theorem log_measurable : Measurable (fun x : V×ℕ ↦ L ν hν x.2 x.1) := by
  apply measurable_from_prod_countable_left
  intro k
  exact (mass_measurable ν hν k).log

theorem sample_measurable {f : Ω→V} (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s (L ν hν) n w (f w)) P := by
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact (log_measurable ν hν).comp_aemeasurable (hf.prodMk (s.law i).aemeasurable)

theorem optimized_log_error {D : Set V} (hp : truth η∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s (mass ν hν) D m)
    {b : V→V}
    (he : TendstoInMeasure P (fun n w ↦ A ν hν η s n w (rootNError m.estimate (truth η) n w)-
      criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ sampleLogLikelihood s (L ν hν) n w (truth η)-
      sampleLogLikelihood s (L ν hν) n w (m.estimate n w)-
      criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro δ hδ
  let S (n : ℕ) := {w | δ≤‖A ν hν η s n w (rootNError m.estimate (truth η) n w)-
      criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))-0‖}
  let T (n : ℕ) := {w | ¬(m.estimate n w∈D ∧ IsMaxOn (productLikelihood s (mass ν hν) n w) D (m.estimate n w))}
  have hST : Tendsto (fun n ↦ P (S n)+P (T n)) atTop (𝓝 0) := by
    simpa [S,T] using (he δ hδ).add hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hST
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono (t:=S n∪T n) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hbad
  simp only [mem_union,not_or,T,mem_setOf_eq,not_not] at hbad
  have hpos := (truth_product_positive ν hν η s n w).trans_le (hbad.2.2 hp)
  have hA : A ν hν η s n w (rootNError m.estimate (truth η) n w)=
      sampleLogLikelihood s (L ν hν) n w (truth η)-sampleLogLikelihood s (L ν hν) n w (m.estimate n w) := by
    unfold A
    rw [if_pos (by rwa [localMap_root η hn]),contrast,localMap_root η hn]
  apply hbad.1
  change δ≤‖A ν hν η s n w (rootNError m.estimate (truth η) n w)-
    criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))-0‖
  rw [hA]
  exact hw

theorem continuous_profile (j : V→L[ℝ]V) (b c : V→V) (hb : Continuous b) (hc : Continuous c) :
    Continuous (fun z ↦ 2*(criterion j z (c z)-criterion j z (b z))) := by
  have h₁ : Continuous (fun z ↦ criterion j z (c z)) :=
    (continuous_criterion j).comp (continuous_id.prodMk hc)
  have h₂ : Continuous (fun z ↦ criterion j z (b z)) :=
    (continuous_criterion j).comp (continuous_id.prodMk hb)
  exact continuous_const.mul (h₁.sub h₂)

set_option maxHeartbeats 400000 in
theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass ν hν) latticeDomain m)
    (hf : ProductMaximizes s (mass ν hν) nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood s (L ν hν) n w (m.estimate n w)-
      sampleLogLikelihood s (L ν hν) n w (f.estimate n w))) atTop id (fun _ ↦ P) chiBarLaw := by
  let M := information ν hν η
  let I := matrixInformation (information_posDef ν hν η)
  let b := argmax halfspace_closed halfspace_zero I
  let c := argmax null_closed null_zero I
  have hb : Continuous b := (argmax_lipschitz halfspace_closed halfspace_convex halfspace_zero I).continuous
  have hc : Continuous c := (argmax_lipschitz null_closed null_convex null_zero I).continuous
  have hcont := continuous_profile (J ν hν η) b c hb hc
  have hCLT := score_clt (p:=truth η) (g:=fun k _ ↦ score ν hν η k) (scoreMoments ν hν η) s
  have hmerr := optimized_log_error ν hν η s (Or.inl rfl) m hm (full_compare ν hν η s m hm).2
  have hferr := optimized_log_error ν hν η s (show truth η∈nullDomain from rfl) f hf (null_compare ν hν η s f hf)
  have hl : TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood s (L ν hν) n w (m.estimate n w)-
      sampleLogLikelihood s (L ν hν) n w (f.estimate n w))) atTop
      (fun z ↦ 2*(criterion (J ν hν η) (J ν hν η z) (c (J ν hν η z))-
        criterion (J ν hν η) (J ν hν η z) (b (J ν hν η z)))) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
    apply limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hcont) (fun n ↦
      ((sample_measurable ν hν η s (m.measurable_estimate n).aemeasurable n).sub
        (sample_measurable ν hν η s (f.measurable_estimate n).aemeasurable n)).const_mul 2)
    rw [tendstoInMeasure_iff_norm] at hmerr hferr ⊢
    intro δ hδ
    let Mv (n : ℕ) (w : Ω) := sampleLogLikelihood s (L ν hν) n w (m.estimate n w)
    let Fv (n : ℕ) (w : Ω) := sampleLogLikelihood s (L ν hν) n w (f.estimate n w)
    let Av (n : ℕ) (w : Ω) := sampleLogLikelihood s (L ν hν) n w (truth η)
    let B (n : ℕ) (w : Ω) := criterion (J ν hν η) (U ν hν η s n w) (b (U ν hν η s n w))
    let C (n : ℕ) (w : Ω) := criterion (J ν hν η) (U ν hν η s n w) (c (U ν hν η s n w))
    let S₁ (n : ℕ) := {w | δ/4≤|Av n w-Mv n w-B n w|}
    let S₂ (n : ℕ) := {w | δ/4≤|Av n w-Fv n w-C n w|}
    have ht₁ : Tendsto (fun n ↦ P (S₁ n)) atTop (𝓝 0) := by
      simpa only [S₁,sub_zero,Real.norm_eq_abs] using hmerr (δ/4) (by positivity)
    have ht₂ : Tendsto (fun n ↦ P (S₂ n)) atTop (𝓝 0) := by
      simpa only [S₂,sub_zero,Real.norm_eq_abs] using hferr (δ/4) (by positivity)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using ht₁.add ht₂) (Eventually.of_forall fun _ ↦ bot_le) ?_
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t:=S₁ n∪S₂ n) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hbad
    simp only [mem_union,not_or] at hbad
    have h₁ := abs_lt.mp (lt_of_not_ge (show ¬δ/4≤|Av n w-Mv n w-B n w| from hbad.1))
    have h₂ := abs_lt.mp (lt_of_not_ge (show ¬δ/4≤|Av n w-Fv n w-C n w| from hbad.2))
    change δ≤‖2*(Mv n w-Fv n w)-2*(C n w-B n w)-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs] at hw
    exact (not_le_of_gt (abs_lt.mpr ⟨by linarith [h₁.2,h₂.1],by linarith [h₁.1,h₂.2]⟩)) hw
  let v := EuclideanSpace.basisFun (Fin 2) ℝ 1
  let w := op M⁻¹ v
  have hv : v≠0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 1) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hmid (x : V) : op M (op M⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef ν hν η).isUnit),map_one]
    rfl
  have hpos : 0<⟪v,w⟫_ℝ := by
    change 0<⟪v,op M⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr (information_posDef ν hν η)).dotProduct_mulVec_pos
      (show WithLp.ofLp v≠0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr (information_posDef ν hν η)).posSemidef hpos
  have hhalf : halfspace={h : V | 0≤⟪v,h⟫_ℝ} := by
    ext h
    change 0≤h 1 ↔ 0≤⟪v,h⟫_ℝ
    rw [EuclideanSpace.basisFun_inner]
  have hnull : nullDomain={h : V | ⟪v,h⟫_ℝ=0} := by
    ext h
    change h 1=0 ↔ ⟪v,h⟫_ℝ=0
    rw [EuclideanSpace.basisFun_inner]
  have hLaw := halfspace_argmax_lr_law halfspace_closed null_closed halfspace_convex null_convex
    halfspace_zero null_zero I hhalf hnull (fun z : V ↦ (rfl : op M z=op M z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:V) M⁻¹).map
      (fun z ↦ 2*(criterion (op M) (op M z) (c (op M z))-criterion (op M) (op M z) (b (op M z))))=chiBarLaw :=
    by simpa only [M,I,b,c,chiBarLaw] using hLaw.map_eq
  have het : (multivariateGaussian (0:V) M⁻¹).map
      (fun z ↦ 2*(criterion (J ν hν η) (J ν hν η z) (c (J ν hν η z))-
        criterion (J ν hν η) (J ν hν η z) (b (J ν hν η z))))=chiBarLaw := he
  simpa only [Measure.map_id,het] using hl.tendsto

end
end Asymptotics.CMBGrowingFace
end
