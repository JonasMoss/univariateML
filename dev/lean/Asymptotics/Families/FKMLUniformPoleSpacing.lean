module

public import Asymptotics.Families.FKMLUniformFaces
import all Asymptotics.Families.FKMLUniformFaces
import Mathlib.Analysis.PSeries
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Spacing control for the FKML endpoint score

Weight each pair by a summable power of its two observation indices.
An integrable kernel controls reciprocal gaps near a sample extreme
along all subsequences with bounded scaled distance to the true edge.

## Deviations
The observations are iid uniform. Bounds are pathwise, with a random
finite constant.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Threshold
open scoped ENNReal
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Pole

local notation "U₀" => (uniformLaw 0 1)
local instance : IsProbabilityMeasure U₀ := uniformLaw_probability zero_lt_one

private def D := (Ioo (0 : ℝ) 1).indicator (fun x ↦ x ^ (-(9/10):ℝ))

private theorem D_nn (x) : 0 ≤ D x :=
  by unfold D; by_cases h : x ∈ Ioo (0 : ℝ) 1
     · rw [indicator_of_mem h];exact (rpow_pos_of_pos h.1 _).le
     · rw [indicator_of_notMem h]

private theorem D_int : Integrable D := by
  rw [D,integrable_indicator_iff measurableSet_Ioo,
    intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one]
  norm_num

private theorem D_meas : Measurable D :=
  Measurable.indicator (by fun_prop) measurableSet_Ioo

private def K (z : ℝ × ℝ) := D z.1 * D (z.2-z.1)

private theorem K_nn (z) : 0 ≤ K z := mul_nonneg (D_nn _) (D_nn _)

private theorem K_int : Integrable K (Measure.prod U₀ U₀) := by
  have hu : U₀ ≤ volume := by simp [uniformLaw,Measure.restrict_le_self]
  have hm : Measurable K :=
    (D_meas.comp measurable_fst).mul (D_meas.comp (measurable_snd.sub measurable_fst))
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨?_,?_⟩
  · exact ae_of_all _ fun x ↦ ((D_int.comp_sub_right x).mono_measure hu).const_mul (D x)
  refine ((D_int.mono_measure hu).mul_const (∫ x, D x)).mono'
    (hm.norm.stronglyMeasurable.integral_prod_right'.aestronglyMeasurable) ?_
  filter_upwards with x
  simp only [Real.norm_eq_abs,abs_of_nonneg (K_nn _)]
  simp only [K,integral_const_mul]
  refine (abs_of_nonneg (mul_nonneg (D_nn x)
    (integral_nonneg (μ := U₀) fun y ↦ D_nn (y-x)))).trans_le ?_
  exact mul_le_mul_of_nonneg_left
    ((integral_mono_measure hu (ae_of_all _ fun _ ↦ D_nn _) (D_int.comp_sub_right x)).trans_eq
      (integral_sub_right_eq_self D x)) (D_nn x)

private def weight (i : ℕ) := (i+1:ℝ) ^ (-(21/20):ℝ)

private theorem weight_sum : Summable weight := by
  have hs : Summable (fun i : ℕ ↦ (i:ℝ) ^ (-(21/20):ℝ)) :=
    Real.summable_nat_rpow.mpr (by norm_num)
  simpa [weight] using! (summable_nat_add_iff 1).mpr hs

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
private theorem ae_summable_nonneg {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (X : ℕ × ℕ → Ω → ℝ) (hX : ∀ j, Integrable (X j) P) (hn : ∀ j ω, 0 ≤ X j ω)
    (hs : Summable (fun j ↦ ∫ ω, X j ω ∂P)) :
    ∀ᵐ ω ∂P, Summable (fun j ↦ X j ω) := by
  have hm (j : ℕ × ℕ) : AEMeasurable (fun ω ↦ ENNReal.ofReal (X j ω)) P :=
    (hX j).aemeasurable.ennreal_ofReal
  have hh : ∀ᵐ ω ∂P, ∑' j, ENNReal.ofReal (X j ω) < ∞ := by
    apply ae_lt_top' (AEMeasurable.tsum hm)
    rw [lintegral_tsum hm]
    simp_rw [← ofReal_integral_eq_lintegral_ofReal (hX _) (ae_of_all _ (hn _))]
    exact hs.tsum_ofReal_ne_top
  filter_upwards [hh] with ω hw
  apply Summable.of_norm
  apply tsum_eNorm_ne_top_iff_summable_norm.mp
  convert hw.ne using 1
  congr with j
  rw [Real.eNorm_eq_ofReal_abs, abs_of_nonneg (hn j ω)]

private theorem pairs (s : IIDSample P U₀) :
    ∀ᵐ w ∂P, Summable (fun z : ℕ × ℕ ↦ weight z.1 * weight z.2 *
      K (s.obs z.1 w,s.obs z.2 w)) := by
  have hw : 0 ≤ weight := by intro i;unfold weight;positivity
  have hm (i j : ℕ) : Integrable (fun w ↦ K (s.obs i w,s.obs j w)) P ∧
      (∫ w, K (s.obs i w,s.obs j w) ∂P) ≤ ∫ z, K z ∂(Measure.prod U₀ U₀) := by
    by_cases h : i = j
    · have e (x : ℝ) : K (x,x) = 0 := by simp [K,D]
      simpa only [h,e,integrable_const,integral_zero,true_and] using
        (integral_nonneg (μ := Measure.prod U₀ U₀) K_nn)
    have hp := (s.independent.indepFun h).hasLaw_prod (s.law i) (s.law j)
    exact ⟨hp.integrable_comp K_int,(hp.integral_comp K_int.aestronglyMeasurable).le⟩
  apply ae_summable_nonneg _ (fun z ↦ (hm z.1 z.2).1.const_mul _)
    (fun z w ↦ mul_nonneg (mul_nonneg (hw _) (hw _)) (K_nn _))
  apply Summable.of_nonneg_of_le _ _ ((weight_sum.mul_of_nonneg weight_sum hw hw).mul_right
    (∫ z, K z ∂(Measure.prod U₀ U₀)))
  · exact fun z ↦ integral_nonneg (fun _ ↦ mul_nonneg (mul_nonneg (hw _) (hw _)) (K_nn _))
  intro z
  rw [integral_const_mul]
  exact mul_le_mul_of_nonneg_left (hm _ _).2 (mul_nonneg (hw _) (hw _))

private theorem sum_power {ι : Type*} (s : Finset ι) (x : ι → ℝ)
    (h : ∀ i ∈ s, 0 ≤ x i) :
    (∑ i ∈ s, x i) ^ (9/10:ℝ) ≤ ∑ i ∈ s, (x i) ^ (9/10:ℝ) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp [zero_rpow (by norm_num : (9/10:ℝ) ≠ 0)]
  | @insert i s hi ih =>
    have ht : ∀ j ∈ s, 0 ≤ x j := fun j hj ↦ h j (Finset.mem_insert_of_mem hj)
    rw [Finset.sum_insert hi,Finset.sum_insert hi]
    exact (rpow_add_le_add_rpow (h i (Finset.mem_insert_self _ _)) (Finset.sum_nonneg ht)
      (by norm_num) (by norm_num)).trans (add_le_add_right (ih ht) _)

private theorem factor {x y n M : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1) (hy : y ∈ Ioo (0 : ℝ) 1)
    (hxy : x < y) (hn : 0 < n) (hm : n * x ≤ M) :
    ((y-x)⁻¹ / (n * √n)) ^ (9/10:ℝ) ≤
    (M ^ (9/10:ℝ) / n ^ (3/20:ℝ)) *
      ((n ^ (-(21/20):ℝ)) * (n ^ (-(21/20):ℝ)) * K (x,y)) := by
  have hu := hx.1
  have hz := sub_pos.mpr hxy
  have hh : y-x ∈ Ioo (0 : ℝ) 1 := ⟨hz,by linarith [hy.2]⟩
  simp only [K,D,indicator_of_mem hx, indicator_of_mem hh]
  refine le_trans ?_ (mul_le_mul_of_nonneg_right
    (div_le_div_of_nonneg_right (rpow_le_rpow (by positivity) hm (by norm_num))
      (by positivity)) (by positivity))
  rw [show n * √n = n ^ (3/2:ℝ) by
    rw [sqrt_eq_rpow,show (3/2:ℝ)=1+1/2 by norm_num,rpow_add hn,rpow_one]]
  rw [div_rpow (by positivity) (by positivity),inv_rpow hz.le,← rpow_mul hn.le,mul_rpow hn.le hu.le,
    ← rpow_add hn, rpow_neg hu.le,rpow_neg hz.le]
  have he : n ^ ((3/2:ℝ)*(9/10)) * n ^ (9/10:ℝ) * n ^ (-(21/20) + -(21/20):ℝ) = n ^ (3/20:ℝ) := by
    rw [← rpow_add hn,← rpow_add hn];norm_num
  rw [← he];field_simp
  exact le_rfl

def reciprocal (x y : ℝ) := if x < y then (y-x)⁻¹ else 0

theorem reciprocal_nn (x y : ℝ) : 0 ≤ reciprocal x y := by
  unfold reciprocal;split
  · exact inv_nonneg.mpr (sub_nonneg.mpr (by linarith))
  · exact le_rfl

private theorem sample_bound {X : ℕ → ℝ}
    (hu : ∀ i, X i ∈ Ioo (0 : ℝ) 1)
    (hp : Summable (fun z : ℕ × ℕ ↦ weight z.1 * weight z.2 * K (X z.1,X z.2)))
    {n : ℕ} (hn : 0 < n) (j : Fin n) {M : ℝ} (hm : (n:ℝ) * X j ≤ M) :
    ((∑ i : Fin n, reciprocal (X j) (X i)) / ((n:ℝ)*√(n:ℝ))) ^ (9/10:ℝ) ≤
      (M ^ (9/10:ℝ) / (n:ℝ) ^ (3/20:ℝ)) *
        ∑' z : ℕ × ℕ, weight z.1 * weight z.2 * K (X z.1,X z.2) := by
  let F := fun z : ℕ × ℕ ↦ weight z.1 * weight z.2 * K (X z.1,X z.2)
  let g := fun i : Fin n ↦ (j.val,i.val)
  have hin : Function.Injective g := by intro i k h; exact Fin.ext (congrArg Prod.snd h)
  have hh : ∑ i : Fin n, F (g i) ≤ ∑' z, F z := by
    rw [← Finset.sum_image (f := F) hin.injOn]
    exact hp.sum_le_tsum _ (fun z _ ↦ mul_nonneg (by unfold weight; positivity) (K_nn _))
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hm' := (mul_pos hn' (hu j).1).trans_le hm
  have hw (k : Fin n) : (n:ℝ) ^ (-(21/20):ℝ) ≤ weight k := by
    apply rpow_le_rpow_of_nonpos (by positivity) _ (by norm_num)
    exact_mod_cast k.isLt
  rw [Finset.sum_div]
  refine (sum_power _ _ (fun i _ ↦ div_nonneg (reciprocal_nn _ _) (by positivity))).trans ?_
  refine le_trans ?_ (mul_le_mul_of_nonneg_left hh (by positivity))
  rw [Finset.mul_sum]
  refine Finset.sum_le_sum fun i _ ↦ ?_
  unfold F g
  have hk := K_nn (X j,X i)
  unfold reciprocal
  split
  · rename_i h
    exact (factor (hu j) (hu i) h hn' hm).trans (mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_right (mul_le_mul (hw j) (hw i) (by positivity)
        (by unfold weight; positivity)) hk) (by positivity))
  rw [zero_div,zero_rpow (by norm_num : (9/10:ℝ) ≠ 0)]
  exact mul_nonneg (by positivity) (mul_nonneg (by unfold weight; positivity) hk)

theorem reciprocal_limit (s : IIDSample P U₀) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ L : ℕ → ℝ,
      (∀ᶠ i in atTop, ∃ j : Fin (N i), L i = s.obs j w) → ∀ M : ℝ,
      (∀ᶠ i in atTop, (N i:ℝ) * L i ≤ M) →
      Tendsto (fun i ↦ (∑ k : Fin (N i), reciprocal (L i) (s.obs k w)) /
        ((N i:ℝ)*√(N i:ℝ))) atTop (𝓝 0) := by
  have h0 : ∀ᵐ x ∂U₀, x ∈ Ioo (0 : ℝ) 1 := by
    simpa only [uniformLaw,sub_zero,ENNReal.ofReal_one,inv_one,one_smul] using
      (ae_restrict_mem (μ:=volume) (measurableSet_Ioo (a := (0 : ℝ)) (b:=1)))
  have h1 : ∀ᵐ w ∂P, ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (p := fun x ↦ x ∈ Ioo (0 : ℝ) 1) (s.law i).aemeasurable
    rwa [(s.law i).map_eq]
  filter_upwards [pairs s,h1] with w hw hu N hn L hl M hm
  have hn' : Tendsto (fun i ↦ (N i:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  let X := fun i ↦ s.obs i w
  let C := ∑' z : ℕ × ℕ, weight z.1 * weight z.2 * K (X z.1,X z.2)
  let R := fun i ↦ (∑ k : Fin (N i), reciprocal (L i) (s.obs k w)) / ((N i:ℝ)*√(N i:ℝ))
  have hr (i) : 0 ≤ R i :=
    div_nonneg (Finset.sum_nonneg (fun _ _ ↦ reciprocal_nn _ _)) (by positivity)
  have ht : Tendsto (fun i ↦ R i ^ (9/10:ℝ)) atTop (𝓝 0) := by
    have hh := ((tendsto_const_nhds (x := M ^ (9/10:ℝ))).div_atTop
      ((tendsto_rpow_atTop (by norm_num : (0 : ℝ)<3/20)).comp hn')).mul_const C
    rw [zero_mul] at hh
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
      (Eventually.of_forall fun i ↦ rpow_nonneg (hr i) _) ?_
    filter_upwards [hl,hm,hn.eventually (eventually_gt_atTop 0)] with i hi hM hn0
    obtain ⟨j,hj⟩ := hi
    unfold R
    rw [hj] at hM ⊢
    exact sample_bound hu hw hn0 j hM
  have hh := ht.rpow_const (Or.inr (by norm_num : (0 : ℝ) ≤ 10/9))
  rw [zero_rpow (by norm_num : (10/9:ℝ) ≠ 0)] at hh
  refine hh.congr fun i ↦ ?_
  rw [← rpow_mul (hr i),show (9/10:ℝ)*(10/9)=1 by norm_num,rpow_one]

variable {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

private theorem oriented_law (hs : 0 < S) (j : Bool) :
    HasLaw (coord j m S) U₀ (Strong.law (param m S)) := by
  have hm : Measurable (coord j m S) := by
    unfold coord orient;split_ifs <;> fun_prop
  refine ⟨hm.aemeasurable,?_⟩
  rw [law_eq m hs]
  cases j
  · exact unit_map m hs
  have he : coord true m S = (fun x : ℝ ↦ 1-x) ∘ coord false m S := by
    ext x
    simp [coord,orient]
    field_simp
    ring
  have hf : Measurable (coord false m S) := by
    unfold coord orient
    simp only [Bool.false_eq_true, ite_false]
    fun_prop
  rw [he,← Measure.map_map (by fun_prop) hf,unit_map m hs]
  have hu : U₀ = volume.restrict (Ioo (0 : ℝ) 1) := by simp [uniformLaw]
  have hi : (fun x : ℝ ↦ 1-x) ⁻¹' Ioo 0 1 = Ioo 0 1 := by
    ext x; simp
  rw [hu,← hi,← Measure.restrict_map (by fun_prop) measurableSet_Ioo,
    ((volume : Measure ℝ).measurePreserving_sub_left 1).map_eq,hi]

def sums (j : Bool) (n : ℕ) (w : Ω) :=
  ∑ k : Fin n, reciprocal (-radius y m j n w) (orient j m (y.obs k w))

private theorem rescale (hs : 0 < S) (a b : ℝ) :
    reciprocal ((S - a) / (2 * S)) ((S + b) / (2 * S)) / (2 * S) =
      reciprocal (-a) b := by
  have h : 0 < 2 * S := by positivity
  simp only [reciprocal,div_lt_div_iff_of_pos_right h,show S - a < S + b ↔ -a < b by
    constructor <;> intro <;> linarith]
  split
  · rw [← sub_div,show S + b - (S - a) = b - -a by ring,inv_div,
      div_right_comm,div_self h.ne',one_div]
  · rw [zero_div]

theorem spacing_control_bounded (hs : 0 < S) (j : Bool) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ e : ℝ,
      (∀ᶠ i in atTop, (N i : ℝ) * (S - radius y m j (N i) w) ≤ e) →
      Tendsto (fun i ↦ sums y j (N i) w / ((N i : ℝ) * √(N i : ℝ))) atTop (𝓝 0) := by
  let g := coord j m S
  have hm : Measurable g := by unfold g coord orient; split_ifs <;> fun_prop
  let s : IIDSample P U₀ :=
    { obs := fun i ↦ g ∘ y.obs i
      independent := y.independent.comp (fun _ ↦ g) (fun _ ↦ hm)
      law := fun i ↦ (oriented_law hs j).comp (y.law i) }
  filter_upwards [reciprocal_limit s] with w hw N hn e he
  let L := fun i ↦ (S - radius y m j (N i) w) / (2 * S)
  have hL : ∀ᶠ i in atTop, ∃ k : Fin (N i), L i = s.obs k w := by
    filter_upwards [hn.eventually (eventually_gt_atTop 0)] with i hi
    obtain ⟨k,hk⟩ := (radius_spec y j m hi w).2
    refine ⟨k,?_⟩
    change L i = (S + orient j m (y.obs k w)) / (2 * S)
    simp only [L,← hk,sub_neg_eq_add]
  have hM : ∀ᶠ i in atTop, (N i : ℝ) * L i ≤ e / (2 * S) := by
    filter_upwards [he] with i hi
    unfold L
    rw [← mul_div_assoc]
    exact div_le_div_of_nonneg_right hi (by positivity)
  have h := (hw N hn L hL (e / (2 * S)) hM).div_const (2 * S)
  rw [zero_div] at h
  refine h.congr fun i ↦ ?_
  rw [div_right_comm,Finset.sum_div,sums]
  congr 1
  exact Finset.sum_congr rfl fun k _ ↦ rescale hs _ _

theorem spacing_control (hs : 0 < S) (j : Bool) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ e : ℝ,
      Tendsto (fun i ↦ (N i : ℝ) * (S - radius y m j (N i) w)) atTop (𝓝 e) →
      Tendsto (fun i ↦ sums y j (N i) w / ((N i : ℝ) * √(N i : ℝ))) atTop (𝓝 0) := by
  filter_upwards [spacing_control_bounded y hs j] with w hw N hn e he
  exact hw N hn (e + 1) ((he.eventually (gt_mem_nhds (lt_add_one _))).mono fun _ h ↦ h.le)

end Asymptotics.FKMLGlobal.Uniform.Cone.Pole
