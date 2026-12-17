module

public import Asymptotics.Basic.IIDMixing
public import Asymptotics.Basic.ScoreNorm
public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGCauchySample
public import Asymptotics.Families.LeftLayerRaceScoreBound
import Asymptotics.Vendor.BinetReal
import all Asymptotics.Families.CauchyLocScale
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Bounds
import Mathlib.Tactic

/-!
# Independence of the Cauchy score and the signed limiting race

Read the first n^(1/4) signs and spacings from the even subsequence and
the remaining coordinates from the odd subsequence. The changed signs
cost at most two per observation. In exponential time the Cauchy score
is a Lipschitz function of the radius, so replacing the first spacings
also costs only a vanishing amount in the normalized sum.

## Deviations

The joint theorem takes score moments at the standardized Cauchy truth
as input. The race observable can be any fixed measurable function into
a Polish normed group.
-/

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGCauchy

open BhattRace (signs law)
open LeftLayerSmallSplice LeftLayerRaceScoreBound
open LeftGammaJointRace (even odd even_meas odd_meas even_law odd_law even_odd_law raw_mean_ae)
open Twopiece4SgedMarkedUniform (signLaw)
local notation "Paths" => BhattRace.Path

noncomputable def bulk (n : ℕ) (x : Paths) : V :=
  finNormalizedScore (fun y ↦ CauchyLocScale.score y center) (obs n x)

private def pick (f : ℕ → ℕ) (w : ℕ → Bool) (i : ℕ) := w (f i)
private def bitsE := pick (fun i ↦ 2*i)
private def bitsO := pick (fun i ↦ 2*i+1)
private def bitsU (n : ℕ) := pick (fun i ↦ if i < preLen n then 2*i else 2*i+1)

private def first := Prod.map bitsE even
private def second := Prod.map bitsO odd
private def joined (n : ℕ) := Prod.map (bitsU n) (smallSplice n)

private theorem bits_pres {f : ℕ → ℕ} (hf : Function.Injective f) :
    MeasurePreserving (pick f) signs signs :=
  ⟨Measurable.of_eval fun j ↦ measurable_pi_apply (f j),
    Measure.map_infinitePi_infinitePi_of_inj (P := fun _ : ℕ ↦ signLaw (1 / 2)) hf⟩

private theorem bitsE_pres : MeasurePreserving bitsE signs signs :=
  bits_pres (by intro i j h; dsimp at h; omega)

private theorem bitsO_pres : MeasurePreserving bitsO signs signs :=
  bits_pres (by intro i j h; dsimp at h; omega)

private theorem bits_pair : MeasurePreserving (fun w ↦ (bitsE w, bitsO w))
    signs (signs.prod signs) := by
  refine ⟨bitsE_pres.measurable.prodMk bitsO_pres.measurable, ?_⟩
  have h := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ signLaw (1/2))
    (e := fun j : ℕ ↦ 2*j) (g := fun j : ℕ ↦ 2*j+1)
    (by intro i j h; dsimp at h; omega)
    (by rw [Set.disjoint_left]; rintro z ⟨i,rfl⟩ ⟨j,h⟩; dsimp at h ⊢; omega)
  exact h.trans (congrArg (fun μ : Measure (ℕ → Bool) ↦ μ.prod signs) bitsE_pres.map_eq)

private theorem joined_pres (n : ℕ) : MeasurePreserving (joined n) law law := by
  have h : MeasurePreserving (bitsU n) signs signs := by
    apply bits_pres
    intro i j h
    dsimp only at h
    split at h <;> split at h <;> omega
  exact h.prod (show MeasurePreserving (smallSplice n) stdExpSpace stdExpSpace from
    ⟨small_meas n, small_law n⟩)

private theorem pair_law : law.map (fun x ↦ (first x, second x)) = law.prod law := by
  let a := signs
  let b := stdExpSpace
  have hs : MeasurePreserving Prod.swap (a.prod b) (b.prod a) := Measure.measurePreserving_swap
  have inner := (measurePreserving_prodAssoc b a b).comp
    ((hs.prod (MeasurePreserving.id b)).comp (measurePreserving_prodAssoc a b b).symm)
  have outer := (measurePreserving_prodAssoc a b (a.prod b)).symm.comp
    (((MeasurePreserving.id a).prod inner).comp (measurePreserving_prodAssoc a a (b.prod b)))
  have h : MeasurePreserving (fun w ↦ (even w, odd w)) b (b.prod b) :=
    ⟨even_meas.prodMk odd_meas, even_odd_law⟩
  exact (outer.comp (bits_pair.prod h)).map_eq

private theorem joined_first (w : Paths) :
    Tendsto (fun n ↦ joined n w) atTop (𝓝 (first w)) := by
  apply Tendsto.prodMk_nhds
  · refine tendsto_pi_nhds.mpr fun i ↦ tendsto_const_nhds.congr' ?_
    filter_upwards [prefix_tends.eventually (eventually_gt_atTop i)] with n hn
    simp [bitsE, bitsU, pick, hn]
  · refine tendsto_pi_nhds.mpr fun i ↦ tendsto_const_nhds.congr' ?_
    filter_upwards [prefix_tends.eventually (eventually_gt_atTop i)] with n hn
    exact (ite_eq_left hn).symm

private theorem radius_eq {n : ℕ} (x : ℕ → ℝ) (i : Fin n) :
    BhattRace.radius n i.val x = exp (-scaledArrival n x i) := by
  rw [BhattRace.radius, BhattRace.clock_eq n i, scaledArrival, neg_div]

private theorem radius_mem {n : ℕ} {x : ℕ → ℝ} (hx : ∀ j, 0 < x j) (i : Fin n) :
    BhattRace.radius n i.val x ∈ Ioo (0:ℝ) 1 := by
  rw [radius_eq]
  refine ⟨exp_pos _, exp_lt_one_iff.mpr (neg_lt_zero.mpr ?_)⟩
  rw [scaled_eq (Fin.pos i)]
  apply Finset.sum_pos'
  · intro j _
    split <;> positivity [hx j.val]
  · refine ⟨i, Finset.mem_univ _, ?_⟩
    rw [ite_eq_left le_rfl]
    exact div_pos (hx _) (Nat.cast_pos.mpr (Nat.sub_pos_of_lt i.isLt))

private theorem score_phase (b : Bool) {r : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) :
    CauchyLocScale.score (sign b * tan (π / 2 * r)) center =
      WithLp.toLp 2 ![sign b * sin (π*r), -cos (π*r)] := by
  let t := π/2*r
  have ht : cos t ≠ 0 := (cos_pos_of_mem_Ioo (x:=t)
    ⟨by unfold t; linarith [pi_pos,mul_pos pi_pos hr.1], by unfold t; nlinarith [pi_pos,hr.2]⟩).ne'
  have hi : ((sign b * tan t)^2 + 1^2)⁻¹ = cos t ^ 2 := by
    rw [mul_pow, sign_sq, one_mul, one_pow, add_comm, inv_one_add_tan_sq ht]
  have hπ : π*r = 2*t := by unfold t; ring
  ext i
  fin_cases i
  · change 2 * (sign b * tan t - 0) * (((sign b * tan t - 0)^2 + 1^2)⁻¹) =
      sign b * sin (π*r)
    rw [sub_zero,hi,hπ,sin_two_mul,tan_eq_sin_div_cos]
    field_simp
  · change (1:ℝ)⁻¹ - 2 * 1 * (((sign b * tan t - 0)^2 + 1^2)⁻¹) = -cos (π*r)
    rw [sub_zero,hi,hπ,cos_two_mul,inv_one]
    ring

private theorem phase_lipschitz (b : Bool) {r s : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1)
    (hs : s ∈ Ioo (0 : ℝ) 1) :
    ‖CauchyLocScale.score (sign b * tan (π / 2 * r)) center -
     CauchyLocScale.score (sign b * tan (π / 2 * s)) center‖ ≤ 2 * π * |r-s| := by
  rw [score_phase b hr,score_phase b hs]
  have h₀ : |sign b * sin (π*r) - sign b * sin (π*s)| ≤ π*|r-s| := by
    rw [← mul_sub,abs_mul,abs_sign,one_mul]
    exact (abs_sin_sub_sin_le _ _).trans_eq (by rw [← mul_sub,abs_mul,abs_of_pos pi_pos])
  have h₁ : |-cos (π*r) - -cos (π*s)| ≤ π*|r-s| := by
    rw [neg_sub_neg,abs_sub_comm]
    exact (abs_cos_sub_cos_le _ _).trans_eq (by rw [← mul_sub,abs_mul,abs_of_pos pi_pos])
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change (sign b * sin (π*r) - sign b * sin (π*s))^2 + (-cos (π*r) - -cos (π*s))^2 ≤ _
  have h₂ := pow_le_pow_left₀ (abs_nonneg _) h₀ 2
  have h₃ := pow_le_pow_left₀ (abs_nonneg _) h₁ 2
  rw [sq_abs] at h₂ h₃
  nlinarith only [h₂, h₃, sq_nonneg (π*|r-s|)]

private theorem radius_diff {n : ℕ} (hn : 0 < n) (hk : 2 * preLen n ≤ n)
    {x : ℕ → ℝ} (hx : ∀ j, 0 < x j) (i : Fin n) :
    |BhattRace.radius n i.val (smallSplice n x) - BhattRace.radius n i.val (odd x)| ≤
      2 / n * prefixSum n x := by
  have hp : ∀ j, 0 ≤ smallSplice n x j := by
    intro j; unfold smallSplice LeftGammaJointRace.splice; split <;> exact (hx _).le
  rw [radius_eq,radius_eq]
  apply (Azurite.DLMF.abs_exp_sub_exp_le (neg_nonpos.mpr (scaled_nonneg hn hp i))
    (neg_nonpos.mpr (scaled_nonneg hn (fun j ↦ (hx _).le) i))).trans
  rw [neg_sub_neg,abs_sub_comm]
  exact arrival_diff hn hk x (fun j ↦ (hx _).le) i

private theorem bulk_change {n : ℕ} (hn : 0 < n) (hk : 2 * preLen n ≤ n)
    {w : Paths} (hw : ∀ j, 0 < w.2 j) :
    ‖bulk n (joined n w) - bulk n (second w)‖ ≤
      2 * ((preLen n:ℝ) / √n) + (4*π) * (prefixSum n w.2 / √n) := by
  have hP : 0 ≤ prefixSum n w.2 := Finset.sum_nonneg fun j _ ↦
    add_nonneg (hw _).le (hw _).le
  have hN : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hp : ∀ j, 0 < smallSplice n w.2 j := by
    intro j; unfold smallSplice LeftGammaJointRace.splice; split <;> exact hw _
  have hq : ∀ j, 0 < odd w.2 j := fun j ↦ hw _
  have hB (x : ℝ) : ‖CauchyLocScale.score x center‖ = 1 :=
    (CauchyLocScale.norm_score center_mem x).trans (show (1:ℝ)⁻¹ = 1 from inv_one)
  let D := 2 * π * (2 / n * prefixSum n w.2)
  have hD : 0 ≤ D := by unfold D; positivity
  let I (j : ℕ) : ℝ := if j < preLen n then 2 else 0
  have hrow (i : Fin n) :
      ‖CauchyLocScale.score (obs n (joined n w) i) center -
        CauchyLocScale.score (obs n (second w) i) center‖ ≤ I i.val + D := by
    by_cases hi : i.val < preLen n
    · exact (norm_sub_le _ _).trans (by unfold I; rw [hB,hB,ite_eq_left hi]; linarith)
    have hb : (joined n w).1 i.val = (second w).1 i.val := by
      change bitsU n w.1 i.val = bitsO w.1 i.val
      simp [bitsU,bitsO,pick,hi]
    unfold I
    rw [obs, obs, hb, ite_eq_right hi, zero_add]
    exact (phase_lipschitz _ (radius_mem hp i) (radius_mem hq i)).trans
      (mul_le_mul_of_nonneg_left (radius_diff hn hk hw i) (by positivity))
  have hI : ∑ i : Fin n, I i.val = (preLen n:ℝ)*2 := by
    rw [Fin.sum_univ_eq_sum_range I,
      ← Finset.sum_subset (Finset.range_subset_range.mpr (show preLen n ≤ n by omega))]
    · simp [I,Finset.sum_ite_of_true,Finset.mem_range]
    · intro j hj hnot
      simp [I,Finset.mem_range.not.mp hnot]
  unfold bulk finNormalizedScore
  rw [← smul_sub,norm_smul,Real.norm_of_nonneg (by positivity),← Finset.sum_sub_distrib]
  calc
    _ ≤ (√(n:ℝ))⁻¹ * (∑ i : Fin n, (I i.val + D)) :=
      mul_le_mul_of_nonneg_left ((norm_sum_le _ _).trans
        (Finset.sum_le_sum fun i _ ↦ hrow i)) (by positivity)
    _ = _ := by
      rw [Finset.sum_add_distrib,hI,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      unfold D
      field_simp
      ring

private theorem change_ae :
    ∀ᵐ w ∂law, Tendsto (fun n ↦ bulk n (joined n w) - bulk n (second w)) atTop (𝓝 0) := by
  let F (w : ℕ→ℝ) (n : ℕ) := (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, w i
  have hE : ∀ᵐ w ∂stdExpSpace, Tendsto (F (even w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun w ↦ Tendsto (F w) atTop (𝓝 1)) even_meas.aemeasurable
      (by rw [even_law]; exact raw_mean_ae)
  have hO : ∀ᵐ w ∂stdExpSpace, Tendsto (F (odd w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun w ↦ Tendsto (F w) atTop (𝓝 1)) odd_meas.aemeasurable
      (by rw [odd_law]; exact raw_mean_ae)
  have h := (show MeasurePreserving Prod.snd law stdExpSpace from measurePreserving_snd)
    |>.quasiMeasurePreserving
  filter_upwards [h.ae Twopiece4GedPathLaw.raw_positive,h.ae hE,h.ae hO] with w hw he ho
  have hMean := (he.comp prefix_tends).add (ho.comp prefix_tends)
  have hPre : Tendsto (fun n ↦ prefixSum n w.2 / √(n:ℝ)) atTop (𝓝 0) := by
    have hl := prefix_ratio.mul hMean
    rw [zero_mul] at hl
    refine hl.congr' ?_
    filter_upwards [prefix_tends.eventually (eventually_gt_atTop (0:ℕ))] with n hn
    simp only [Function.comp_apply,prefixSum,F,Finset.sum_add_distrib]
    have hk : (preLen n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    field_simp [hk]
  have hlim := (prefix_ratio.const_mul 2).add (hPre.const_mul (4*π))
  rw [mul_zero,mul_zero,add_zero] at hlim
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_ge_atTop (4:ℕ)] with n hn
  have hk : 2 * preLen n ≤ n := by
    have h₁ := Nat.sqrt_le_self (Nat.sqrt n)
    have h₂ := Nat.sqrt_le' n
    unfold preLen
    nlinarith
  exact bulk_change (by omega) hk hw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
  {Y : Paths → E}

local notation "scoreAt" => (fun y ↦ CauchyLocScale.score y center)
local notation "J₀" => CauchyLocScale.information center
local notation "Q₀" => cauchyMeasure 0 1

theorem bulk_measurable (h : ScoreMoments Q₀ scoreAt J₀) (n : ℕ) : Measurable (bulk n) := by
  have hm := h.measurable_score
  unfold bulk finNormalizedScore
  fun_prop

theorem bulk_clt (s : IIDSample P Q₀) (h : ScoreMoments Q₀ scoreAt J₀) :
    TendstoInDistribution bulk atTop id (fun _ ↦ law) (multivariateGaussian 0 J₀) := by
  refine ⟨fun n ↦ (bulk_measurable h n).aemeasurable, aemeasurable_id, ?_⟩
  refine (h.clt s).tendsto.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  let F (y : Fin n → ℝ) := finNormalizedScore scoreAt y
  have hF : Measurable F := by
    have hm := h.measurable_score
    unfold F finNormalizedScore
    fun_prop
  have hsym (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) : F (y ∘ σ) = F y :=
    congrArg ((sqrt n)⁻¹ • ·) (Equiv.sum_comp σ (fun i ↦ CauchyLocScale.score (y i) center))
  have he : normalizedScore s scoreAt n = fun x ↦ F (fun i ↦ s.obs i.val x) :=
    funext (normalizedScore_eq_fin s scoreAt n)
  change P.map (normalizedScore s scoreAt n) = law.map (bulk n)
  rw [he]
  exact iid_law s hn hF hsym

/-- The limiting score is independent of every fixed measurable observable
of the full sequence of spacings and marks. -/
theorem joint_bulk (s : IIDSample P Q₀) (h : ScoreMoments Q₀ scoreAt J₀) (hY : Measurable Y) :
    TendstoInDistribution (fun n w ↦ (Y w, bulk n w)) atTop
      (fun p : Paths × V ↦ (Y p.1, p.2))
      (fun _ ↦ law) (law.prod (multivariateGaussian 0 J₀)) := by
  have : PolishSpace (ℕ → Bool) := by constructor
  have : PolishSpace Paths := by constructor
  have hE : MeasurePreserving first law law :=
    bitsE_pres.prod (show MeasurePreserving even stdExpSpace stdExpSpace from ⟨even_meas,even_law⟩)
  exact IIDMixing.joint_of_splice joined_pres hE (bitsO_pres.measurable.prodMap odd_meas)
    pair_law (ae_of_all _ joined_first) (bulk_measurable h) (bulk_clt s h) change_ae hY

/-- A moving estimator may also use extra randomness on a coupling space. -/
theorem joint_bulk_coupled {Ξ : Type*} [MeasurableSpace Ξ] {R : Measure Ξ}
    [IsProbabilityMeasure R] (s : IIDSample P Q₀) (hm : ScoreMoments Q₀ scoreAt J₀)
    {X : Ξ → Paths} (hX : MeasurePreserving X R law) {A : ℕ → Ξ → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) R)
    (h : TendstoInMeasure R A atTop (fun w ↦ Y (X w))) :
    TendstoInDistribution (fun n w ↦ (A n w, bulk n (X w))) atTop
      (fun p : Paths × V ↦ (Y p.1, p.2))
      (fun _ ↦ R) (law.prod (multivariateGaussian 0 J₀)) := by
  have hJ := joint_bulk s hm hY
  have hL : TendstoInDistribution (fun n w ↦ (Y (X w), bulk n (X w))) atTop
      (fun p : Paths × V ↦ (Y p.1, p.2))
      (fun _ ↦ R) (law.prod (multivariateGaussian 0 J₀)) := by
    refine ⟨fun n ↦ ((hY.prodMk (bulk_measurable hm n)).comp hX.measurable).aemeasurable,
      hJ.aemeasurable_limit, hJ.tendsto.congr fun n ↦ Subtype.ext ?_⟩
    change law.map (fun x ↦ (Y x, bulk n x)) = R.map ((fun x ↦ (Y x, bulk n x)) ∘ X)
    rw [← Measure.map_map (hY.prodMk (bulk_measurable hm n)) hX.measurable, hX.map_eq]
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hL ?_ (fun n ↦
    (hA n).prodMk ((bulk_measurable hm n).comp hX.measurable).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine (tendstoInMeasure_iff_norm.mp h ε hε).congr fun n ↦ ?_
  congr 1
  ext w
  simp only [mem_ofPred_eq, Pi.sub_apply, Pi.zero_apply, sub_zero, Prod.norm_def,
    Prod.fst_sub, Prod.snd_sub, sub_self, norm_zero, max_eq_left (norm_nonneg _)]

end Asymptotics.NIGCauchy
