module

public import Asymptotics.Families.GrowingSizeCone
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.BBinomFreeGrowingProduct
noncomputable section
open Face FaceHessianCommon DiscreteGrowingSizeFace
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure X}
  (s : IIDSample P μ) (mass : X→V→ℝ) (p : V)
  (J : V→L[ℝ]V) (U : ℕ→Ω→V)

def productContrast (n : ℕ) (w : Ω) (h : V) :=
  if 0<productLikelihood s mass n w (localMap p n h) then
    log (productLikelihood s mass n w p)-log (productLikelihood s mass n w (localMap p n h))
  else max 1 (criterion J (U n w) h)

theorem productContrast_zero (n : ℕ) (w : Ω) (hp : 0<productLikelihood s mass n w p) :
    productContrast s mass p J U n w 0=0 := by simp [productContrast,hp]

theorem product_minimizes_local {D : Set V} (hp : p∈D)
    (hpos : ∀ n w,0<productLikelihood s mass n w p)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m) :
    Tendsto (fun n ↦ P {w | ¬(rootNError m.estimate p n w∈localDomain D p n ∧
       IsMinOn (productContrast s mass p J U n w) (localDomain D p n) (rootNError m.estimate p n w))})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ zero_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw
  change ¬(rootNError m.estimate p n w∈localDomain D p n ∧
    IsMinOn (productContrast s mass p J U n w) (localDomain D p n) (rootNError m.estimate p n w)) at hw
  change ¬(m.estimate n w∈D ∧ IsMaxOn (productLikelihood s mass n w) D (m.estimate n w))
  contrapose! hw
  let x := rootNError m.estimate p n w
  have he : localMap p n x=m.estimate n w := by
    change localMap p n (rootNError m.estimate p n w)=m.estimate n w
    rw [localMap_apply,rootNError,← scale_eq hn,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',
      one_smul,add_comm,sub_add_cancel]
  have hxpos : 0<productLikelihood s mass n w (m.estimate n w) := (hpos n w).trans_le (hw.2 hp)
  have hx : x∈localDomain D p n := by change localMap p n x∈D; rw [he]; exact hw.1
  have hxA : productContrast s mass p J U n w x =
      log (productLikelihood s mass n w p)-log (productLikelihood s mass n w (m.estimate n w)) := by
    unfold productContrast
    rw [if_pos (by rwa [he]),he]
  refine ⟨hx,?_⟩
  intro y hy
  have hyD : localMap p n y∈D := hy
  change productContrast s mass p J U n w x≤productContrast s mass p J U n w y
  rw [hxA]
  unfold productContrast
  by_cases hypos : 0<productLikelihood s mass n w (localMap p n y)
  · rw [if_pos hypos]
    exact sub_le_sub_left (log_le_log hypos (hw.2 hyD)) _
  · rw [if_neg hypos]
    have hz := log_le_log (hpos n w) (hw.2 hp)
    have h1 := le_max_left 1 (criterion J (U n w) y)
    linarith

def ProductLowerExpansion (D : Set V) (κ : ℝ) : Prop :=
  ∃ r>0, Tendsto (fun n ↦ P {w | ∃ h∈localDomain D p n, 0<‖h‖ ∧
    ‖h‖≤scale n*r ∧ κ/4*‖h‖^2≤criterion J (U n w) h-productContrast s mass p J U n w h}) atTop (𝓝 0)

theorem product_bounded_of_consistent {D : Set V} (hp : p∈D) (H : Information J)
    (hpos : ∀ n w,0<productLikelihood s mass n w p)
    (hU : BoundedInProbability P U)
    (hexp : ProductLowerExpansion s mass p J U D H.curvature)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m)
    (hcons : Consistent P m.estimate p) :
    BoundedInProbability P (rootNError m.estimate p) := by
  intro η hη
  have hquarter : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨S, hS, hu⟩ := hU (η / 4) hquarter
  obtain ⟨r, hr, he⟩ := hexp
  let R := 4 * S / H.curvature
  let A := productContrast s mass p J U
  let B := localDomain D p
  let M := rootNError m.estimate p
  refine ⟨R, div_nonneg (by positivity) H.positive.le, ?_⟩
  have hc := (tendstoInMeasure_iff_norm.mp hcons) r hr
  filter_upwards [hu, he.eventually (Iio_mem_nhds hquarter),
    hc.eventually (Iio_mem_nhds hquarter),
    (product_minimizes_local s mass p J U hp hpos m hm).eventually (Iio_mem_nhds hquarter),
    eventually_gt_atTop (0 : ℕ)] with n hnU hnE hnC hnM hn
  let S₁ := {ω | S < ‖U n ω‖}
  let S₂ := {ω | ∃ h ∈ B n, 0 < ‖h‖ ∧ ‖h‖ ≤ scale n * r ∧
    H.curvature / 4 * ‖h‖ ^ 2 ≤ criterion J (U n ω) h - A n ω h}
  let S₃ := {ω | r ≤ ‖m.estimate n ω - p‖}
  let S₄ := {ω | ¬ (M n ω ∈ B n ∧ IsMinOn (A n ω) (B n) (M n ω))}
  have hs : {ω | R < ‖M n ω‖} ⊆ S₁ ∪ S₂ ∪ S₃ ∪ S₄ := by
    intro ω hw
    by_contra hh
    simp only [mem_union, not_or] at hh
    let x := M n ω
    have hx : R < ‖x‖ := hw
    have hxpos : 0 < ‖x‖ := (div_nonneg (by positivity) H.positive.le).trans_lt hx
    have hxsmall : ‖x‖ ≤ scale n * r := by
      change ‖Real.sqrt (n : ℝ) • (m.estimate n ω - p)‖ ≤ _
      rw [norm_smul, ← scale_eq hn, Real.norm_of_nonneg (scale_pos n).le]
      exact mul_le_mul_of_nonneg_left (le_of_lt (not_le.mp hh.1.2)) (scale_pos n).le
    have hmin := not_not.mp hh.2
    have hAx : A n ω x ≤ 0 :=
      (hmin.2 (zero_mem_local D p hp n)).trans (productContrast_zero s mass p J U n ω (hpos n ω)).le
    have herror := lt_of_not_ge (fun h ↦ hh.1.1.2 ⟨x, hmin.1, hxpos, hxsmall, h⟩)
    have hlin := (real_inner_le_norm (U n ω) x).trans
      (mul_le_mul_of_nonneg_right (le_of_not_gt hh.1.1.1) (norm_nonneg _))
    have hq := H.lower x
    have hhx := mul_lt_mul_of_pos_right ((div_lt_iff₀ H.positive).mp hx) hxpos
    have hhx' : 4 * (S * ‖x‖) < H.curvature * ‖x‖ ^ 2 := by nlinarith only [hhx]
    unfold criterion at herror
    linarith
  calc
    _ ≤ P (S₁ ∪ S₂ ∪ S₃ ∪ S₄) := measure_mono hs
    _ ≤ P S₁ + P S₂ + P S₃ + P S₄ :=
      (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ < η := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnU hnE) hnC) hnM
      have eq : η / 4 + η / 4 + η / 4 + η / 4 = η := by
        calc
          _ = (η / 4) * 4 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact eq ▸ ht

theorem optimized_product_error {D : Set V} (hp : p∈D)
    (hpos : ∀ n w,0<productLikelihood s mass n w p)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m)
    {b : V→V}
    (he : TendstoInMeasure P (fun n w ↦ productContrast s mass p J U n w (rootNError m.estimate p n w)-
      criterion J (U n w) (b (U n w))) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ log (productLikelihood s mass n w p)-
      log (productLikelihood s mass n w (m.estimate n w))-
      criterion J (U n w) (b (U n w))) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro δ hδ
  let S (n : ℕ) := {w | δ≤‖productContrast s mass p J U n w (rootNError m.estimate p n w)-
      criterion J (U n w) (b (U n w))-0‖}
  let T (n : ℕ) := {w | ¬(m.estimate n w∈D ∧ IsMaxOn (productLikelihood s mass n w) D (m.estimate n w))}
  have hST : Tendsto (fun n ↦ P (S n)+P (T n)) atTop (𝓝 0) := by
    simpa [S,T] using (he δ hδ).add hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hST
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono (t:=S n∪T n) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hbad
  simp only [mem_union,not_or,T,mem_setOf_eq,not_not] at hbad
  have hf := (hpos n w).trans_le (hbad.2.2 hp)
  have he : localMap p n (rootNError m.estimate p n w)=m.estimate n w := by
    rw [localMap_apply,rootNError,← scale_eq hn,smul_smul,inv_mul_cancel₀ (scale_pos n).ne',
      one_smul,add_comm,sub_add_cancel]
  have hA : productContrast s mass p J U n w (rootNError m.estimate p n w)=
      log (productLikelihood s mass n w p)-log (productLikelihood s mass n w (m.estimate n w)) := by
    unfold productContrast
    rw [if_pos (by rwa [he]),he]
  apply hbad.1
  change δ≤‖productContrast s mass p J U n w (rootNError m.estimate p n w)-
    criterion J (U n w) (b (U n w))-0‖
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
theorem profile_product_lr {M : Matrix (Fin 3) (Fin 3) ℝ} (hM : M.PosDef)
    (hCLT : TendstoInDistribution U atTop (op M : V→V) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹))
    {D F : Set V} (hp : p∈D) (hf : p∈F)
    (hpos : ∀ n w,0<productLikelihood s mass n w p)
    {C E : Set V} (hC : IsClosed C) (hE : IsClosed E) (hc : Convex ℝ C) (he : Convex ℝ E)
    (hC0 : (0:V)∈C) (hE0 : (0:V)∈E)
    {v : V} (hv : v≠0) (hhalf : C={x | 0≤⟪v,x⟫_ℝ}) (hnull : E={x | ⟪v,x⟫_ℝ=0})
    (hsubD : ∀ n,localDomain D p n⊆C) (hrecD : Recovers (localDomain D p) C)
    (hsubF : ∀ n,localDomain F p n⊆E) (hrecF : Recovers (localDomain F p) E)
    (hexpD : UniformExpansion P (localDomain D p) (productContrast s mass p (op M) U) (op M) U)
    (hexpF : UniformExpansion P (localDomain F p) (productContrast s mass p (op M) U) (op M) U)
    (m f : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m) (hfm : ProductMaximizes s mass F f)
    (htD : BoundedInProbability P (rootNError m.estimate p)) (htF : BoundedInProbability P (rootNError f.estimate p))
    (hmeas : ∀ n,AEMeasurable (fun w ↦ log (productLikelihood s mass n w (m.estimate n w))-
      log (productLikelihood s mass n w (f.estimate n w))) P) :
    TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s mass n w (m.estimate n w))-
      log (productLikelihood s mass n w (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw := by
  let I := matrixInformation hM
  let b := argmax hC hC0 I
  let c := argmax hE hE0 I
  have hb : Continuous b := (argmax_lipschitz hC hc hC0 I).continuous
  have hc' : Continuous c := (argmax_lipschitz hE he hE0 I).continuous
  have hcont := continuous_profile (op M) b c hb hc'
  have hU := boundedInProbability_of_limit hCLT
  have hmerr := optimized_product_error s mass p (op M) U hp hpos m hm
    (compare hC hc hC0 I hsubD hrecD hU hexpD (product_minimizes_local s mass p (op M) U hp hpos m hm) htD).2
  have hferr := optimized_product_error s mass p (op M) U hf hpos f hfm
    (compare hE he hE0 I hsubF hrecF hU hexpF (product_minimizes_local s mass p (op M) U hf hpos f hfm) htF).2
  have hl : TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s mass n w (m.estimate n w))-
      log (productLikelihood s mass n w (f.estimate n w)))) atTop
      (fun z ↦ 2*(criterion (op M) (op M z) (c (op M z))-
        criterion (op M) (op M z) (b (op M z)))) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
    apply limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hcont) (fun n ↦ (hmeas n).const_mul 2)
    rw [tendstoInMeasure_iff_norm] at hmerr hferr ⊢
    intro δ hδ
    let Mv (n : ℕ) (w : Ω) := log (productLikelihood s mass n w (m.estimate n w))
    let Fv (n : ℕ) (w : Ω) := log (productLikelihood s mass n w (f.estimate n w))
    let Av (n : ℕ) (w : Ω) := log (productLikelihood s mass n w p)
    let B (n : ℕ) (w : Ω) := criterion (op M) (U n w) (b (U n w))
    let C (n : ℕ) (w : Ω) := criterion (op M) (U n w) (c (U n w))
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
  let w := op M⁻¹ v
  have hmid (x : V) : op M (op M⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp hM.isUnit),map_one]
    rfl
  have hpos' : 0<⟪v,w⟫_ℝ := by
    change 0<⟪v,op M⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr hM).dotProduct_mulVec_pos
      (show WithLp.ofLp v≠0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr hM).posSemidef hpos'
  have hLaw := halfspace_argmax_lr_law hC hE hc he hC0 hE0 I hhalf hnull
    (fun z : V ↦ (rfl : op M z=op M z)) (hmid v) hpos' hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have hmap : (multivariateGaussian (0:V) M⁻¹).map
      (fun z ↦ 2*(criterion (op M) (op M z) (c (op M z))-criterion (op M) (op M z) (b (op M z))))=chiBarLaw :=
    hLaw.map_eq
  simpa only [Measure.map_id,hmap] using hl.tendsto

end
end Asymptotics.BBinomFreeGrowingProduct
end
