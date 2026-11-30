module

public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.AE7Student
public import UnivariateML.Family.Student2Inward
public import UnivariateML.Family.Student2Normal
public import UnivariateML.Family.StudentCauchy
public import UnivariateML.Family.StudentGeodesic
public import UnivariateML.Family.StudentHeldShape
public import UnivariateML.Generic.CX2Crossing
import UnivariateML.Generic.W1Bounds
import UnivariateML.Generic.CT1LogReplay
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Algebra.Order.Floor.Ring
import Mathlib.Algebra.Order.Floor.Semiring
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The exact replicated Student path

The relative log likelihood uses the exact replicated data, the unique
conditional scale at each positive shape, and rational certificates for
the two endpoint orders and the intervening shape comparisons.
-/

@[expose] public section

open Set Filter Real MeasureTheory
open scoped Topology

namespace UnivariateML.CX2StudentPath

noncomputable section

private def leftRadii : Fin 6 → ℝ :=
  ![47824/1000000,828300/1000000,47379/1000000,
    162880/1000000,337914/1000000,326079611/1000000]

private def rightRadii : Fin 6 → ℝ :=
  ![36672/1000000,772301/1000000,47294/1000000,
    144816/1000000,322601/1000000,335645682/1000000]

def counts : Fin 6 → ℕ := ![300000,4000000,4000000,4800000,3100000,1]

private def pathParameter (t : ℝ) : ℝ := min 1 (max 0 t)

/-- The exact affine radii on the path interval. Clipping away from its
endpoints gives a continuous extension with positive radii. -/
@[no_expose] def radius (t : ℝ) (i : Fin 6) : ℝ :=
  leftRadii i+pathParameter t*(rightRadii i-leftRadii i)

private def q (t : ℝ) (i : Fin 6) := (radius t i)^2

abbrev SampleIndex := Fin 2 × (Σ i, Fin (counts i))

abbrev sampleSize := Fintype.card SampleIndex

private def signedObservation (t : ℝ) (p : SampleIndex) : ℝ :=
  if p.1 = 0 then -radius t p.2.1 else radius t p.2.1

/-- One replicated copy of each sign, with the exact counts in the source. -/
@[no_expose] def sample (t : ℝ) : Fin sampleSize → ℝ :=
  fun j ↦ signedObservation t (Fintype.equivFin SampleIndex |>.symm j)

private theorem count_pos (i : Fin 6) : 0 < counts i := by
  fin_cases i <;> decide

private theorem size_eq : sampleSize = 32400002 := by
  unfold sampleSize SampleIndex
  rw [Fintype.card_prod, Fintype.card_sigma]
  norm_num [counts,Fin.sum_univ_succ]

private theorem path_mem (t : ℝ) : pathParameter t ∈ Icc (0:ℝ) 1 := by
  unfold pathParameter
  exact ⟨le_min zero_le_one (le_max_left _ _),min_le_left _ _⟩

private theorem radius_pos (t : ℝ) (i : Fin 6) : 0 < radius t i := by
  have ht := path_mem t
  unfold radius
  fin_cases i <;> norm_num [leftRadii,rightRadii] <;> linarith only [ht.1,ht.2]

private theorem q_pos (t : ℝ) (i : Fin 6) : 0 < q t i := sq_pos_of_pos (radius_pos t i)

private theorem q_continuous (i : Fin 6) : Continuous (fun t ↦ q t i) := by
  unfold q radius pathParameter
  fun_prop

private def average (f : Fin 6 → ℝ) := (∑ i, (counts i:ℝ)*f i)/16200001

private theorem average_const (c : ℝ) : average (fun _ ↦ c) = c := by
  unfold average
  norm_num [counts,Fin.sum_univ_succ]
  ring

private theorem average_mono {f g : Fin 6 → ℝ} (h : ∀ i, f i ≤ g i) :
    average f ≤ average g := by
  apply div_le_div_of_nonneg_right _ (by norm_num)
  exact Finset.sum_le_sum fun i _ ↦ mul_le_mul_of_nonneg_left (h i) (Nat.cast_nonneg _)

private theorem average_strict {f g : Fin 6 → ℝ} (h : ∀ i, f i ≤ g i)
    (j : Fin 6) (hj : f j < g j) : average f < average g := by
  apply div_lt_div_of_pos_right _ (by norm_num)
  refine Finset.sum_lt_sum (fun i _ ↦ mul_le_mul_of_nonneg_left (h i) (Nat.cast_nonneg _)) ?_
  exact ⟨j,Finset.mem_univ _,mul_lt_mul_of_pos_left hj (Nat.cast_pos.mpr (count_pos j))⟩

private theorem average_continuous {X : Type*} [TopologicalSpace X] {f : X → Fin 6 → ℝ}
    (hf : ∀ i, Continuous (fun x ↦ f x i)) : Continuous (fun x ↦ average (f x)) := by
  apply Continuous.div_const
  exact continuous_finsetSum _ (fun i _ ↦ (hf i).const_mul (counts i : ℝ))

private def score (t v z : ℝ) := (v+1)*average (fun i ↦ q t i/(q t i+z))-1

private theorem score_strictAnti (t : ℝ) {v : ℝ} (hv : 0 < v) :
    StrictAntiOn (score t v) (Ici 0) := by
  intro a ha b hb hab
  have h (i : Fin 6) : q t i/(q t i+b) < q t i/(q t i+a) :=
    div_lt_div_of_pos_left (q_pos t i) (add_pos_of_pos_of_nonneg (q_pos t i) ha)
      (add_lt_add_right hab _)
  have hE := average_strict (fun i ↦ (h i).le) 0 (h 0)
  exact sub_lt_sub_right (mul_lt_mul_of_pos_left hE (by positivity)) 1

private theorem root_exists (t : ℝ) {v : ℝ} (hv : 0 < v) :
    ∃! z, 0 < z ∧ score t v z = 0 := by
  let Q := ∑ i, q t i
  have hQ (i : Fin 6) : q t i ≤ Q := Finset.single_le_sum
    (fun j _ ↦ (q_pos t j).le) (Finset.mem_univ i)
  have hQ0 : 0 < Q := (q_pos t 0).trans_le (hQ 0)
  let B := (v+1)*Q
  have hB : 0 < B := mul_pos (by positivity) hQ0
  have h0 : score t v 0 = v := by
    unfold score
    have h (i : Fin 6) : q t i/(q t i+0) = 1 := by simp [(q_pos t i).ne']
    simp_rw [h,average_const,mul_one,add_sub_cancel_right]
  have hb : score t v B < 0 := by
    have h (i : Fin 6) : q t i/(q t i+B) < 1/(v+1) := by
      rw [div_lt_div_iff₀ (by positivity [q_pos t i]) (by positivity)]
      have hh := mul_le_mul_of_nonneg_right (hQ i) (show 0 ≤ v+1 by positivity)
      unfold B
      linarith only [hh,q_pos t i]
    have hh := average_strict (fun i ↦ (h i).le) 0 (h 0)
    rw [average_const] at hh
    have ht := mul_lt_mul_of_pos_left hh (show 0 < v+1 by positivity)
    rw [mul_one_div_cancel (show v+1 ≠ 0 by positivity)] at ht
    exact sub_neg.mpr ht
  have hC : ContinuousOn (score t v) (Icc 0 B) := by
    unfold score average
    apply ContinuousOn.sub _ continuousOn_const
    apply ContinuousOn.const_mul
    apply ContinuousOn.div_const
    apply continuousOn_finsetSum
    intro i _
    apply ContinuousOn.const_mul
    exact continuousOn_const.div (by fun_prop)
      (fun z hz ↦ (add_pos_of_pos_of_nonneg (q_pos t i) hz.1).ne')
  obtain ⟨z,hz,he⟩ := intermediate_value_Icc' hB.le hC ⟨hb.le,by rw [h0]; exact hv.le⟩
  have hz0 : 0 < z := lt_of_le_of_ne hz.1 (by rintro rfl; rw [h0] at he; exact hv.ne' he)
  refine ⟨z,⟨hz0,he⟩,?_⟩
  rintro u ⟨hu,hU⟩
  exact (score_strictAnti t hv).injOn hu.le hz0.le (hU.trans he.symm)

/-- The positive squared kernel width of the unique conditional scale. -/
@[no_expose] def width (t v : ℝ) : ℝ := if hv : 0 < v then (root_exists t hv).exists.choose else 1

private theorem width_spec (t : ℝ) {v : ℝ} (hv : 0 < v) :
    0 < width t v ∧ score t v (width t v) = 0 := by
  rw [width,dif_pos hv]
  exact (root_exists t hv).exists.choose_spec

private theorem width_enclosure {t v a b : ℝ} (hv : 0 < v) (ha : 0 ≤ a) (hb : 0 ≤ b)
    (hlo : 0 ≤ score t v a) (hhi : score t v b ≤ 0) :
    width t v ∈ Icc a b := by
  obtain ⟨hw,hW⟩ := width_spec t hv
  have h := score_strictAnti t hv
  constructor
  · by_contra! hn
    exact (h hw.le ha hn).not_ge (hW ▸ hlo)
  · by_contra! hn
    exact (h hb hw.le hn).not_ge (hW ▸ hhi)

private theorem score_continuous {z : ℝ} (hz : 0 ≤ z) :
    Continuous (fun p : ℝ × ℝ ↦ score p.1 p.2 z) := by
  unfold score
  apply Continuous.sub _ continuous_const
  apply Continuous.mul (continuous_snd.add continuous_const)
  apply average_continuous
  intro i
  have h := (q_continuous i).comp (continuous_fst (X := ℝ) (Y := ℝ))
  exact h.div (h.add continuous_const) (fun p ↦ (add_pos_of_pos_of_nonneg (q_pos p.1 i) hz).ne')

private theorem width_continuousAt (t : ℝ) {v : ℝ} (hv : 0 < v) :
    ContinuousAt (fun p : ℝ × ℝ ↦ width p.1 p.2) (t,v) := by
  obtain ⟨wpos,hz⟩ := width_spec t hv
  rw [Metric.continuousAt_iff]
  intro ε hε
  let z := width t v
  let a := max (z/2) (z-ε/2)
  let b := z+ε/2
  have ha0 : 0 < a := (half_pos wpos).trans_le (le_max_left _ _)
  have haz : a < z := max_lt (by linarith) (by linarith)
  have hzb : z < b := by unfold b; linarith
  have hae := score_strictAnti t hv ha0.le wpos.le haz
  have hbe := score_strictAnti t hv wpos.le (wpos.trans hzb).le hzb
  change score t v z < score t v a at hae
  change score t v b < score t v z at hbe
  rw [show score t v z=0 from hz] at hae hbe
  have he₁ : ∀ᶠ p : ℝ × ℝ in 𝓝 (t,v), 0 < score p.1 p.2 a :=
    ((score_continuous ha0.le).continuousAt (x := (t,v))).tendsto.eventually (eventually_gt_nhds hae)
  have he₂ : ∀ᶠ p : ℝ × ℝ in 𝓝 (t,v), score p.1 p.2 b < 0 :=
    ((score_continuous (wpos.trans hzb).le).continuousAt (x := (t,v))).tendsto.eventually (eventually_lt_nhds hbe)
  have he₃ := (continuous_snd.continuousAt (x := (t,v))).tendsto.eventually (eventually_gt_nhds hv)
  obtain ⟨δ,hδ,hB⟩ := Metric.mem_nhds_iff.mp ((he₁.and he₂).and he₃ : _)
  refine ⟨δ,hδ,?_⟩
  intro p hp
  have ⟨⟨h1,h2⟩,h3⟩ := hB (Metric.mem_ball.mpr hp)
  have he := width_enclosure h3 ha0.le (wpos.trans hzb).le h1.le h2.le
  rw [Real.dist_eq]
  apply abs_lt.mpr
  change -ε < width p.1 p.2-z ∧ width p.1 p.2-z < ε
  have ha' := le_max_right (z/2) (z-ε/2)
  unfold b at he
  exact ⟨by linarith only [he.1,ha',hε],by linarith only [he.2,hε]⟩

private def relativeHeight (t v z : ℝ) :=
  TDist.logNormalizer v+log (2*π)/2-log (z/v)/2 -
    (v+1)/2*average (fun i ↦ log (1+q t i/z))

/-- The centered profile per observation, with the additive Gaussian
normalizing constant removed. -/
@[no_expose] def profile (t v : ℝ) := relativeHeight t v (width t v)

private theorem norm_continuousAt {v : ℝ} (hv : 0 < v) :
    ContinuousAt TDist.logNormalizer v := by
  unfold TDist.logNormalizer
  have h (x : ℝ) (hx : 0 < x) : ContinuousAt Gamma x :=
    (Real.differentiableAt_Gamma (s := x) (fun n hh ↦ by
      linarith [Nat.cast_nonneg (α := ℝ) n])).continuousAt
  have h1 : ContinuousAt (fun y : ℝ ↦ Gamma ((y+1)/2)) v := by
    change ContinuousAt (Gamma ∘ (fun y : ℝ ↦ (y+1)/2)) v
    apply ContinuousAt.comp (f := fun y : ℝ ↦ (y+1)/2) (g := Gamma)
    · exact h ((v+1)/2) (half_pos (by linarith))
    · fun_prop
  have h2 : ContinuousAt (fun y : ℝ ↦ Gamma (y/2)) v := by
    change ContinuousAt (Gamma ∘ (fun y : ℝ ↦ y/2)) v
    exact ContinuousAt.comp (f := fun y : ℝ ↦ y/2) (h (v/2) (half_pos hv)) (by fun_prop)
  exact ((h1.log (Gamma_pos_of_pos (by positivity)).ne').sub
    (h2.log (Gamma_pos_of_pos (by positivity)).ne')).sub
    (((show ContinuousAt (fun y : ℝ ↦ y*π) v by fun_prop).log (mul_pos hv pi_pos).ne').div_const 2)

private theorem clipped_profile_continuous :
    Continuous (fun p : ℝ × ℝ ↦ profile p.1 (max p.2 2)) := by
  let V (p : ℝ × ℝ) : ℝ := max p.2 2
  have hV : Continuous V := continuous_snd.max continuous_const
  have hVpos (p : ℝ × ℝ) : 0 < V p := zero_lt_two.trans_le (le_max_right _ _)
  let W (p : ℝ × ℝ) := width p.1 (V p)
  have hW : Continuous W := continuous_iff_continuousAt.mpr fun p ↦ by
    change ContinuousAt ((fun q : ℝ × ℝ ↦ width q.1 q.2) ∘
      (fun q : ℝ × ℝ ↦ (q.1,V q))) p
    exact ContinuousAt.comp (f := fun q : ℝ × ℝ ↦ (q.1,V q))
      (width_continuousAt p.1 (hVpos p)) ((continuous_fst.prodMk hV).continuousAt)
  have hWpos (p : ℝ × ℝ) : 0 < W p := (width_spec _ (hVpos p)).1
  have hN : Continuous (fun p : ℝ × ℝ ↦ TDist.logNormalizer (V p)) :=
    continuous_iff_continuousAt.mpr fun p ↦ (norm_continuousAt (hVpos p)).comp hV.continuousAt
  have hLogs : Continuous (fun p : ℝ × ℝ ↦ average (fun i ↦ log (1+q p.1 i/W p))) := by
    apply average_continuous
    intro i
    have ht := ((q_continuous i).comp continuous_fst).div hW (fun p ↦ (hWpos p).ne')
    exact (ht.const_add 1).log (fun p ↦ (add_pos_of_pos_of_nonneg one_pos
      (div_nonneg (q_pos _ _).le (hWpos p).le)).ne')
  exact ((hN.add continuous_const).sub
    (((hW.div hV (fun p ↦ (hVpos p).ne')).log (fun p ↦ (div_pos (hWpos p) (hVpos p)).ne')).div_const 2)).sub
    (((hV.add continuous_const).div_const 2).mul hLogs)

private theorem sum_sample (t : ℝ) (f : ℝ → ℝ) :
    (∑ i, f (sample t i)) =
      ∑ i, (counts i:ℝ)*(f (-radius t i)+f (radius t i)) := by
  classical
  calc
    _ = ∑ j : SampleIndex, f (signedObservation t j) :=
      (Fintype.sum_equiv (Fintype.equivFin SampleIndex) _ _ (fun j ↦ by
        simp only [sample, Equiv.symm_apply_apply])).symm
    _ = _ := by
      rw [Fintype.sum_prod_type,Fin.sum_univ_two]
      simp only [signedObservation,ite_true,show (1:Fin 2) ≠ 0 by decide,ite_false]
      rw [Fintype.sum_sigma,Fintype.sum_sigma,← Finset.sum_add_distrib]
      apply Finset.sum_congr rfl
      intro i _
      simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_add]
private theorem sum_count : (∑ i : Fin 6, (counts i:ℝ)) = 16200001 := by
  norm_num [counts,Fin.sum_univ_succ]

private theorem sample_size_pos : 0 < sampleSize := by rw [size_eq]; decide

private theorem sample_nonzero (t : ℝ) (i : Fin sampleSize) : sample t i ≠ 0 := by
  unfold sample signedObservation
  split
  · exact neg_ne_zero.mpr (radius_pos t _).ne'
  · exact (radius_pos t _).ne'

private theorem sample_fewer_than_half (t a : ℝ) :
    2*TDist.multiplicity (sample t) a < sampleSize := by
  classical
  have h0 : radius t 0 ≠ radius t 5 := by
    have h := path_mem t
    unfold radius leftRadii rightRadii
    simp
    linarith only [h.1,h.2]
  have he (i : Fin 6) : 0 < radius t i := radius_pos t i
  have H : (TDist.multiplicity (sample t) a : ℝ) =
      ∑ i, (counts i:ℝ) * ((if -radius t i = a then 1 else 0) +
        (if radius t i = a then 1 else 0)) := by
    trans (∑ j, if sample t j = a then (1:ℝ) else 0)
    · simp only [TDist.multiplicity,Finset.sum_boole]
    · exact sum_sample t (fun y ↦ if y = a then 1 else 0)
  have hsum (f : Fin 6 → ℝ) (hf : ∃ i, f i ≠ a) :
      (∑ i, (counts i:ℝ)*(if f i = a then 1 else 0)) < 16200001 := by
    rw [← sum_count]
    obtain ⟨i,hi⟩ := hf
    apply Finset.sum_lt_sum
    · intro j _
      split_ifs <;> simp [Nat.cast_nonneg]
    · refine ⟨i,Finset.mem_univ _,?_⟩
      simp only [hi,if_false,mul_zero]
      exact Nat.cast_pos.mpr (count_pos i)
  have hlt : (TDist.multiplicity (sample t) a:ℝ) < 16200001 := by
    rcases le_or_gt 0 a with ha | ha
    · have hn (i : Fin 6) : -radius t i ≠ a := by linarith [he i]
      simp only [hn,if_false,zero_add] at H
      rw [H]
      apply hsum
      by_contra! h
      exact h0 ((h 0).trans (h 5).symm)
    · have hp (i : Fin 6) : radius t i ≠ a := by linarith [he i]
      simp only [hp,if_false,add_zero] at H
      rw [H]
      apply hsum
      by_contra! h
      exact h0 (neg_injective ((h 0).trans (h 5).symm))
  have hNat : TDist.multiplicity (sample t) a < (16200001:ℕ) := by exact_mod_cast hlt
  have hlt' : 2 * TDist.multiplicity (sample t) a < (32400002:ℕ) :=
    Nat.mul_lt_mul_of_pos_left hNat (by decide : 0 < (2:ℕ))
  exact hlt'.trans_le size_eq.ge

private theorem centered_width_score (t : ℝ) {v s : ℝ} :
    TDist.scaleScore (sample t) 0 v s = (32400002:ℝ)*score t v (v*s^2) := by
  unfold TDist.scaleScore score average
  rw [sum_sample t (fun y ↦ (v+1)*(y-0)^2/(v*s^2+(y-0)^2))]
  simp only [sub_zero,neg_sq,q]
  simp_rw [add_comm (v*s^2) ((radius t _)^2),mul_div_assoc]
  simp only [show ((sampleSize : ℕ):ℝ) = 32400002 by rw [size_eq]; norm_num]
  have hh (i : Fin 6) :
      (counts i : ℝ) * ((v+1)*(radius t i)^2/((radius t i)^2+v*s^2) +
        (v+1)*(radius t i)^2/((radius t i)^2+v*s^2)) =
        (2*(v+1))*((counts i:ℝ)*((radius t i)^2/((radius t i)^2+v*s^2))) := by ring
  simp_rw [← mul_div_assoc, hh, ← Finset.mul_sum]
  ring

private theorem centered_log_equiv (t : ℝ) {v s : ℝ} (hv : 0 < v) (hs : 0 < s) :
    TDist.logLik (sample t) 0 v s =
      32400002*(relativeHeight t v (v*s^2)-log (2*π)/2) := by
  unfold TDist.logLik
  rw [sum_sample t (fun y ↦ TDist.logNormalizer v-log s-(v+1)/2*log (1+(y-0)^2/(v*s^2)))]
  simp only [sub_zero, neg_sq]
  let F := (fun i : Fin 6 ↦ log (1+(radius t i)^2/(v*s^2)))
  have hfun (i : Fin 6) :
      (counts i:ℝ)*((TDist.logNormalizer v-log s-(v+1)/2*F i) +
        (TDist.logNormalizer v-log s-(v+1)/2*F i)) =
        (counts i:ℝ)*(2*(TDist.logNormalizer v-log s))-(v+1)*((counts i:ℝ)*F i) := by ring
  change (∑ i, (counts i:ℝ)*((TDist.logNormalizer v-log s-(v+1)/2*F i) +
    (TDist.logNormalizer v-log s-(v+1)/2*F i))) = _
  simp_rw [hfun]
  rw [Finset.sum_sub_distrib,← Finset.sum_mul,← Finset.mul_sum,sum_count]
  unfold relativeHeight average q
  have he : v*s^2/v = s^2 := by field_simp
  rw [he,log_pow]
  change _ = 32400002*(TDist.logNormalizer v+log (2*π)/2-2*log s/2 -
    (v+1)/2*((∑ i,(counts i:ℝ)*F i)/16200001)-log (2*π)/2)
  ring

private def optimalScale (t v : ℝ) := sqrt (width t v/v)

private theorem optimal_scale_pos (t : ℝ) {v : ℝ} (hv : 0 < v) :
    0 < optimalScale t v := sqrt_pos.mpr (div_pos (width_spec t hv).1 hv)

private theorem optimal_scale_square (t : ℝ) {v : ℝ} (hv : 0 < v) :
    v*(optimalScale t v)^2 = width t v := by
  unfold optimalScale
  rw [sq_sqrt (div_pos (width_spec t hv).1 hv).le]
  field_simp

private theorem profile_log (t : ℝ) {v : ℝ} (hv : 0 < v) :
    TDist.logLik (sample t) 0 v (optimalScale t v) =
      32400002*(profile t v-log (2*π)/2) := by
  rw [centered_log_equiv t hv (optimal_scale_pos t hv), optimal_scale_square t hv]
  rfl

private theorem scale_best (t : ℝ) {v : ℝ} (hv : 0 < v) :
    IsMaxOn (TDist.logLik (sample t) 0 v) (Ioi 0) (optimalScale t v) := by
  have hNo (i : Fin (sampleSize)) : sample t i ≠ 0 := sample_nonzero t i
  have hx : ∃ i, sample t i ≠ 0 := ⟨⟨0,sample_size_pos⟩,hNo _⟩
  have he : 0 < TDist.exponent (sample t) 0 v := by
    have mz : TDist.multiplicity (sample t) 0 = 0 := by
      unfold TDist.multiplicity
      rw [Finset.filter_eq_empty_iff.mpr (fun i _ ↦ hNo i),Finset.card_empty]
    unfold TDist.exponent
    rw [mz]
    have hn : (0:ℝ) < ((sampleSize : ℕ):ℝ) := Nat.cast_pos.mpr sample_size_pos
    rw [Nat.cast_zero,sub_zero,sub_zero]
    exact mul_pos hv hn
  have hS : TDist.scaleScore (sample t) 0 v (optimalScale t v) = 0 := by
    rw [centered_width_score t, optimal_scale_square t hv, (width_spec t hv).2, mul_zero]
  exact (((TDist.heldLocation_maximum (sample t) 0 hv hx).2 he).2 _ (optimal_scale_pos t hv)).mpr hS

private theorem reflect_logLik (t m v s : ℝ) :
    TDist.logLik (sample t) (-m) v s = TDist.logLik (sample t) m v s := by
  unfold TDist.logLik
  rw [sum_sample t (fun y ↦ TDist.logNormalizer v-log s-(v+1)/2*log (1+(y- -m)^2/(v*s^2))),
    sum_sample t (fun y ↦ TDist.logNormalizer v-log s-(v+1)/2*log (1+(y-m)^2/(v*s^2)))]
  apply Finset.sum_congr rfl
  intro i _
  have h1 : (-radius t i- -m)^2 = (radius t i-m)^2 := by ring
  have h2 : (radius t i- -m)^2 = (-radius t i-m)^2 := by ring
  rw [h1,h2,add_comm]

private theorem joint_best (t : ℝ) {v : ℝ} (hv : 1 ≤ v) :
    IsMaxOn (fun p : ℝ × ℝ ↦ TDist.logLik (sample t) p.1 v p.2)
      (univ ×ˢ Ioi 0) (0,optimalScale t v) := by
  let D := (univ : Set ℝ) ×ˢ Ioi (0:ℝ)
  let L := fun p : ℝ × ℝ ↦ TDist.logLik (sample t) p.1 v p.2
  have hv0 : 0 < v := zero_lt_one.trans_le hv
  have hn : 0 < sampleSize := sample_size_pos
  have hAtom : ∀ i, 0 < TDist.exponent (sample t) (sample t i) v := by
    intro i
    have h := sample_fewer_than_half t (sample t i)
    have hh : (2:ℝ)*TDist.multiplicity (sample t) (sample t i) < sampleSize := by exact_mod_cast h
    let M : ℝ := TDist.multiplicity (sample t) (sample t i)
    have hM : 0 ≤ M := Nat.cast_nonneg _
    have hQ : 0 < (sampleSize:ℝ) - M := by
      change (2:ℝ)*M < sampleSize at hh
      linarith only [hM,hh]
    have hm := mul_le_mul_of_nonneg_right hv hQ.le
    unfold TDist.exponent
    push_cast
    change 0 < v*((sampleSize:ℝ)-M)-M
    linarith only [hh,hm]
  obtain ⟨p,hp,hm⟩ := StudentHeldShape.lst_strict_atoms_attain (sample t) hn hv0 hAtom
  let p' : ℝ × ℝ := (-p.1,p.2)
  have hp' : p' ∈ D := ⟨mem_univ _,hp.2⟩
  have hR : IsMaxOn L D p' := by
    intro w hw
    change L w ≤ TDist.logLik (sample t) (-p.1) v p.2
    rw [reflect_logLik]
    exact hm hw
  have hEq : p' = p := by
    rcases hv.eq_or_lt with h | h
    · have he : v = 1 := h.symm
      subst v
      obtain ⟨o,_,ho⟩ := (StudentCauchy.lst_df_one_unique_iff (sample t) hn).mpr
        (sample_fewer_than_half t)
      exact (ho _ ⟨hp',hR⟩).trans (ho _ ⟨hp,hm⟩).symm
    · exact StudentGeodesic.lst_held_df_unique (sample t) hn h hp'.2 hp.2 hR hm
  have hp0 : p.1 = 0 := by
    have he := congrArg Prod.fst hEq
    change -p.1 = p.1 at he
    linarith only [he]
  intro w hw
  have ht := hm hw
  change L w ≤ TDist.logLik (sample t) p.1 v p.2 at ht
  rw [hp0] at ht
  exact ht.trans ((scale_best t hv0) hp.2)

private theorem radius_caps (t : ℝ) :
    (∀ i, radius t i ≤ 336) ∧
    (∀ i, i ≠ 5 → radius t i ≤ 1) ∧ (7/10:ℝ) ≤ radius t 1 := by
  have ht := path_mem t
  refine ⟨?_,?_,?_⟩
  · intro i
    unfold radius
    fin_cases i <;> norm_num [leftRadii,rightRadii] <;> linarith only [ht.1,ht.2]
  · intro i hi
    unfold radius
    fin_cases i <;> first | exact (hi rfl).elim | norm_num [leftRadii,rightRadii] <;> linarith only [ht.1,ht.2]
  · unfold radius
    norm_num [leftRadii,rightRadii]
    try linarith only [ht.1,ht.2]

private theorem average_add (f g : Fin 6 → ℝ) :
    average (fun i ↦ f i+g i) = average f + average g := by
  unfold average
  simp_rw [mul_add,Finset.sum_add_distrib,add_div]

private theorem average_mul (f : Fin 6 → ℝ) (x : ℝ) :
    average (fun i ↦ x*f i) = x*average f := by
  unfold average
  simp_rw [mul_left_comm (counts (_ : Fin 6):ℝ) x,← Finset.mul_sum, mul_div_assoc]

private theorem average_second_lower (t : ℝ) :
    (4*10^6:ℝ)*(7/10)^2/16200001 ≤ average (q t) := by
  unfold average
  apply div_le_div_of_nonneg_right _ (by norm_num)
  have h := Finset.single_le_sum (f := fun i : Fin 6 ↦ (counts i:ℝ)*q t i)
    (fun i _ ↦ mul_nonneg (Nat.cast_nonneg _) (q_pos t i).le)
    (Finset.mem_univ (1 : Fin 6))
  have hl := mul_le_mul_of_nonneg_left (pow_le_pow_left₀
    (by norm_num : (0:ℝ) ≤ 7/10) (radius_caps t).2.2 2) (Nat.cast_nonneg (counts 1) (α := ℝ))
  have hc : (counts 1:ℝ) = 4*10^6 := by norm_num [counts]
  rw [← hc]
  exact hl.trans h

private theorem average_fourth_upper (t : ℝ) : average (fun i ↦ (q t i)^2) ≤ 800 := by
  let c (i : Fin 6) := if i = 5 then (336:ℝ)^4 else 1
  have h (i : Fin 6) : (q t i)^2 ≤ c i := by
    unfold c q
    rw [← pow_mul]
    by_cases he : i = 5
    · rw [if_pos he]
      exact pow_le_pow_left₀ (radius_pos t i).le ((radius_caps t).1 i) _
    · rw [if_neg he]
      simpa using pow_le_pow_left₀ (radius_pos t i).le ((radius_caps t).2.1 i he) 4
  exact (average_mono h).trans (by norm_num [average,c,counts,Fin.sum_univ_succ])

private theorem lower_scale_for_large_shape (t : ℝ) {v : ℝ} (hv : 4000000 ≤ v) :
    3/10 ≤ optimalScale t v := by
  let Q := (336:ℝ)^2
  let a := (3/10:ℝ)^2
  let c := a+Q/4000000
  have ha : 0 < a := by norm_num [a]
  have hv0 : 0 < v := by linarith
  have hQ : 0 < Q := by norm_num [Q]
  have hc : 0 < c := by unfold c; positivity
  have hB (i : Fin 6) : q t i+v*a ≤ v*c := by
    unfold c
    have hi : q t i ≤ Q :=
      pow_le_pow_left₀ (radius_pos t i).le ((radius_caps t).1 i) _
    have hh := mul_le_mul_of_nonneg_right hv hQ.le
    linarith only [hi,hh]
  have hRat (i : Fin 6) : q t i/c ≤ (v+1)*(q t i/(q t i+v*a)) := by
    have he : q t i/c = v*(q t i/(v*c)) := by field_simp
    rw [he]
    have hh := div_le_div_of_nonneg_left (q_pos t i).le
      (add_pos (q_pos t i) (mul_pos hv0 ha)) (hB i)
    exact (mul_le_mul_of_nonneg_left hh hv0.le).trans
      (mul_le_mul_of_nonneg_right (by linarith) (by positivity [q_pos t i]))
  have ht : 0 < score t v (v*a) := by
    have h := average_mono hRat
    have he :
        average (fun i ↦ q t i/c) = average (q t)/c := by
      simp_rw [div_eq_mul_inv, mul_comm (q t _) c⁻¹,average_mul]
      ring
    rw [he,average_mul] at h
    have h₂ := average_second_lower t
    have h₃ : c < average (q t) := by unfold c a Q; linarith only [h₂]
    have h₄ : 1 < average (q t)/c := (lt_div_iff₀ hc).mpr (by simpa using h₃)
    exact sub_pos.mpr (h₄.trans_le h)
  have h := width_enclosure hv0 (mul_nonneg hv0.le ha.le) (width_spec t hv0).1.le ht.le
    (le_of_eq (width_spec t hv0).2)
  have hS := h.1
  rw [← optimal_scale_square t hv0, mul_le_mul_iff_right₀ hv0] at hS
  have hz := optimal_scale_pos t hv0
  change (3/10:ℝ)^2 ≤ (optimalScale t v)^2 at hS
  exact (pow_le_pow_iff_left₀ (by norm_num) hz.le (by decide : (2:ℕ) ≠ 0)).mp hS

private theorem log_quadratic_lower {y : ℝ} (hy : 0 ≤ y) : y-y^2/2 ≤ log (1+y) := by
  let F (x : ℝ) := log (1+x)-x+x^2/2
  have hD (x : ℝ) (hx : 0 ≤ x) : HasDerivAt F (1/(1+x)-1+x) x := by
    let h := hasDerivAt_id x
    convert ((((h.const_add 1).log (show 1+x ≠ 0 by positivity)).sub h).add ((h.pow 2).div_const 2))
      using 1
    · rfl
    · simp only [id_eq]; ring
  have hM : MonotoneOn F (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
      (fun x hx ↦ (hD x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hD x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    intro x hx
    have hx0 : 0 ≤ x := interior_subset hx
    rw [(hD x hx0).deriv]
    have hh : 1/(1+x)-1+x = x^2/(1+x) := by
      field_simp [show 1+x ≠ 0 by positivity]; ring
    rw [hh]
    positivity
  have hh := hM (show (0:ℝ) ∈ Ici 0 from le_rfl) hy hy
  unfold F at hh
  norm_num at hh
  linarith only [hh]

/-- The relative centered Gaussian height at its conditional RMS scale. -/
@[no_expose] def normalHeight (t : ℝ) := -1/2-log (average (q t))/2

/-- Above the large-df cutoff, the centered profile exceeds its
Gaussian face by at most seven thousandths per observation. -/
theorem large_shape_upper (t : ℝ) {v : ℝ} (hv : 4000000 ≤ v) :
    profile t v ≤ normalHeight t + 7/1000 := by
  let s := optimalScale t v
  let M := average (q t)
  let Q := average (fun i ↦ (q t i)^2)
  have hv0 : 0 < v := by linarith
  have hs0 : 0 < s := optimal_scale_pos t hv0
  have hs : 3/10 ≤ s := lower_scale_for_large_shape t hv
  have hM : 0 < M := (show 0 < (4*10^6:ℝ)*(7/10)^2/16200001 by norm_num).trans_le
    (average_second_lower t)
  have hQ : Q ≤ 800 := average_fourth_upper t
  have hG : log (M/s^2) ≤ M/s^2-1 := log_le_sub_one_of_pos (by positivity)
  rw [log_div hM.ne' (sq_pos_of_pos hs0).ne', log_pow] at hG
  have hnrm : -log s-M/(2*s^2) ≤ normalHeight t := by
    unfold normalHeight
    change _ ≤ -1/2-log M/2
    have he : M/(2*s^2) = (M/s^2)/2 := by ring
    rw [he]
    linarith only [hG]
  have hA : TDist.logNormalizer v+log (2*π)/2 ≤ 0 := by
    linarith only [Student2Normal.normalizer_le_gaussian hv0]
  let W := v*s^2
  have hW : 0 < W := by unfold W; positivity
  have hQ' : M/W-Q/(2*W^2) ≤ average (fun i ↦ log (1+q t i/W)) := by
    have h := average_mono (fun i ↦ log_quadratic_lower (div_nonneg (q_pos t i).le hW.le))
    have he (i : Fin 6) : q t i/W-(q t i/W)^2/2 =
        (1/W)*q t i+(-(1/(2*W^2)))*(q t i)^2 := by ring
    simp_rw [he,average_add,average_mul] at h
    convert h using 1
    ring
  have hB : profile t v ≤ -log s-M/(2*s^2) + (1+1/v)*Q/(4*v*s^4) := by
    unfold profile relativeHeight
    rw [← optimal_scale_square t hv0]
    change TDist.logNormalizer v+log (2*π)/2-log (W/v)/2 -
      (v+1)/2*average (fun i ↦ log (1+q t i/W)) ≤ _
    have he : W/v = s^2 := by unfold W; field_simp
    rw [he,log_pow]
    have h := mul_le_mul_of_nonneg_left hQ' (show 0 ≤ (v+1)/2 by positivity)
    have h1 : (v+1)/2*(M/W - Q/(2*W^2)) =
        M/(2*s^2)+M/(2*v*s^2)-(1+1/v)*Q/(4*v*s^4) := by
      unfold W
      field_simp
      ring
    rw [h1] at h
    linarith only [h,hA,show 0 ≤ M/(2*v*s^2) by positivity]
  have hE : (1+1/v)*Q/(4*v*s^4) ≤ 7/1000 := by
    apply (div_le_iff₀ (show 0 < 4*v*s^4 by positivity)).mpr
    have hv' : (1:ℝ)/v ≤ 1/10 := one_div_le_one_div_of_le (by norm_num) (by linarith)
    have hq := mul_le_mul_of_nonneg_right hQ (show 0 ≤ 1+1/v by positivity)
    rw [mul_comm] at hq
    have hS := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 3/10) hs 4
    have hden := mul_le_mul hv hS (by norm_num : (0:ℝ) ≤ (3/10)^4) hv0.le
    nlinarith only [hq,hv',hden]
  exact hB.trans (add_le_add hnrm hE)

private theorem small_normalizer_bound {v : ℝ} (hv : 0 < v) :
    TDist.logNormalizer v ≤ log v/2-log 2 := by
  let x := v/2
  let p := x/(x+1/2)
  let q := (1/2)/(x+1/2)
  let G := log ∘ Gamma
  have hx : 0 < x := half_pos hv
  have hp : 0 ≤ p := by dsimp [p]; positivity
  have hq : 0 ≤ q := by dsimp [q]; positivity
  have hS : p+q = 1 := by unfold p q; rw [← add_div,div_self (by positivity)]
  have ha : (1/2:ℝ) ∈ Ioi 0 := by norm_num
  have hb : x+1 ∈ Ioi (0:ℝ) := show 0 < x+1 by positivity
  have h₁ := Real.convexOn_log_Gamma.2 ha hb hq hp (by linarith only [hS] : q+p=1)
  have h₂ := Real.convexOn_log_Gamma.2 ha hb hp hq hS
  have he₁ : q*(1/2)+p*(x+1) = x+1/2 := by unfold p q; field_simp; ring
  have he₂ : p*(1/2)+q*(x+1) = 1 := by unfold p q; field_simp; ring
  simp only [smul_eq_mul] at h₁ h₂
  change G (q*(1/2)+p*(x+1)) ≤ q*G (1/2)+p*G (x+1) at h₁
  change G (p*(1/2)+q*(x+1)) ≤ p*G (1/2)+q*G (x+1) at h₂
  rw [he₁] at h₁
  rw [he₂] at h₂
  have h : G (x+1/2)+G 1 ≤ G (1/2)+G (x+1) := by
    nlinarith only [h₁,h₂,congrArg (fun t : ℝ ↦ t*G (1/2)) hS,
      congrArg (fun t : ℝ ↦ t*G (x+1)) hS]
  have hG1 : G 1 = 0 := by simp [G,Gamma_one]
  have hG2 : G (1/2) = log π/2 := by
    simp only [G,Function.comp_apply]
    rw [Gamma_one_half_eq, log_sqrt pi_pos.le]
  have hGx : G (x+1) = log x + G x := by
    unfold G
    simp only [Function.comp_apply]
    rw [Gamma_add_one hx.ne',log_mul hx.ne' (Gamma_pos_of_pos hx).ne']
  rw [hG1,hG2,hGx] at h
  have hx' : log x = log v-log 2 := log_div hv.ne' (by norm_num)
  unfold TDist.logNormalizer
  rw [show (v+1)/2 = x+1/2 by unfold x; ring, log_mul hv.ne' pi_pos.ne']
  change G (x+1/2) - G x - (log v+log π)/2 ≤ _
  linarith only [h,hx']

private def oneHeight (r v s : ℝ) :=
  TDist.logNormalizer v-log s-(v+1)/2*log (1+r^2/(v*s^2))

private theorem small_one_height {r v s : ℝ} (hr : 0 < r) (hv : 0 < v) (hv1 : v ≤ 1)
    (hs : 0 < s) :
    oneHeight r v s ≤ log (v/2)-log r := by
  let x : Fin 1 → ℝ := fun _ ↦ r
  have hR : ∃ i, x i ≠ 0 := ⟨0,hr.ne'⟩
  have he : 0 < TDist.exponent x 0 v := by
    simp [TDist.exponent,TDist.multiplicity,x,hr.ne',hv]
  have hS : TDist.scaleScore x 0 v r = 0 := by
    simp [TDist.scaleScore,x,Fin.sum_univ_one]
    field_simp
    ring
  have hmax := (((TDist.heldLocation_maximum x 0 hv hR).2 he).2 r hr).mpr hS
  have hB := hmax (show s ∈ Ioi 0 from hs)
  change TDist.logLik x 0 v s ≤ TDist.logLik x 0 v r at hB
  have hF : oneHeight r v r ≤ log (v/2)-log r := by
    have hl : -log v ≤ log (1+1/v) := by
      rw [← log_inv, inv_eq_one_div]
      exact log_le_log (one_div_pos.mpr hv) (le_add_of_nonneg_left zero_le_one)
    have hln : 0 ≤ log (1+1/v) := log_nonneg (le_add_of_nonneg_right (one_div_pos.mpr hv).le)
    have hA := mul_le_mul_of_nonneg_right (show (1/2:ℝ) ≤ (v+1)/2 by linarith) hln
    unfold oneHeight
    have he : r^2/(v*r^2) = 1/v := by field_simp
    rw [he,log_div hv.ne' (by norm_num)]
    linarith only [small_normalizer_bound hv,hl,hA]
  have hh (w : ℝ) : TDist.logLik x 0 v w = oneHeight r v w := by
    simp [TDist.logLik,x,oneHeight,Fin.sum_univ_one]
  rw [hh,hh] at hB
  exact hB.trans hF

private theorem radius_floor (t : ℝ) (i : Fin 6) :
    (![9/250,2/3,9/250,7/50,8/25,1] : Fin 6 → ℝ) i ≤ radius t i := by
  have ht := path_mem t
  unfold radius
  fin_cases i <;> norm_num [leftRadii,rightRadii] <;> linarith only [ht.1,ht.2]

private theorem average_log_radius_lower (t : ℝ) :
    -(2:ℝ) ≤ average (fun i ↦ log (radius t i)) := by
  have he := exp_one_gt_d9
  have heHalf : 3/2 ≤ exp (1/2) := by linarith [add_one_le_exp (1/2:ℝ)]
  have heP (j : ℕ) (hj : j ≠ 0) : (27/10:ℝ)^j < exp j := by
    have h := pow_lt_pow_left₀ (show (27/10:ℝ) < exp 1 by linarith only [he])
      (by norm_num) hj
    rwa [← exp_nat_mul, mul_one] at h
  let c : Fin 6 → ℝ := ![-7/2,-1/2,-7/2,-2,-3/2,0]
  have h (i : Fin 6) : c i ≤ log (radius t i) := by
    apply (le_log_iff_exp_le (radius_pos t i)).mpr
    apply le_trans _ (radius_floor t i)
    fin_cases i
    · change exp (-7/2:ℝ) ≤ 9/250
      rw [show (-7:ℝ)/2= -(3+1/2) by norm_num, exp_neg,inv_eq_one_div,exp_add]
      apply (div_le_iff₀ (by positivity)).mpr
      have h := mul_le_mul (heP 3 (by decide)).le heHalf (by norm_num) (exp_pos _).le
      norm_num at h ⊢
      linarith only [h]
    · change exp (-1/2:ℝ) ≤ 2/3
      rw [show (-1:ℝ)/2= -(1/2) by norm_num, exp_neg,inv_eq_one_div]
      exact (div_le_iff₀ (exp_pos _)).mpr (by linarith only [heHalf])
    · change exp (-7/2:ℝ) ≤ 9/250
      rw [show (-7:ℝ)/2= -(3+1/2) by norm_num, exp_neg,inv_eq_one_div,exp_add]
      apply (div_le_iff₀ (by positivity)).mpr
      have h := mul_le_mul (heP 3 (by decide)).le heHalf (by norm_num) (exp_pos _).le
      norm_num at h ⊢
      linarith only [h]
    · change exp (-2:ℝ) ≤ 7/50
      rw [exp_neg,inv_eq_one_div]
      exact (div_le_iff₀ (exp_pos _)).mpr (by
        have h := heP 2 (by decide)
        norm_num at h ⊢
        linarith only [h])
    · change exp (-3/2:ℝ) ≤ 8/25
      rw [show (-3:ℝ)/2= -(1+1/2) by norm_num, exp_neg,inv_eq_one_div,exp_add]
      apply (div_le_iff₀ (by positivity)).mpr
      have h := mul_le_mul (heP 1 (by decide)).le heHalf (by norm_num) (exp_pos _).le
      norm_num at h ⊢
      linarith only [h]
    · change exp 0 ≤ 1
      exact exp_zero.le
  exact (show -(2:ℝ) ≤ average c by norm_num [average,c,counts,Fin.sum_univ_succ]).trans
    (average_mono h)

/-- The exact replicated profile is below zero at every shape up to
one twentieth. This gives the small-shape side of the joint cover. -/
theorem small_shape_upper (t : ℝ) {v : ℝ} (hv : 0 < v) (hv' : v ≤ 1/20) : profile t v < 0 := by
  let s := optimalScale t v
  have hs : 0 < s := optimal_scale_pos t hv
  have hh := profile_log t hv
  unfold TDist.logLik at hh
  rw [sum_sample t (fun y ↦ TDist.logNormalizer v-log s-(v+1)/2*log (1+(y-0)^2/(v*s^2)))] at hh
  simp only [sub_zero,neg_sq] at hh
  change (∑ i, (counts i:ℝ)*(oneHeight (radius t i) v s+oneHeight (radius t i) v s)) =
    32400002*(profile t v-log (2*π)/2) at hh
  have hx (i : Fin 6) : oneHeight (radius t i) v s ≤ log (v/2)-log (radius t i) :=
    small_one_height (radius_pos t i) hv (hv'.trans (by norm_num)) hs
  have h := average_mono hx
  unfold average at h
  have h₁ : (∑ i, (counts i:ℝ)*(oneHeight (radius t i) v s+oneHeight (radius t i) v s)) =
      2*(∑ i, (counts i:ℝ)*oneHeight (radius t i) v s) := by
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    ring
  rw [h₁] at hh
  have hR : (∑ i : Fin 6, (counts i:ℝ)*(log (v/2)-log (radius t i))) =
      16200001*log (v/2) - ∑ i, (counts i:ℝ)*log (radius t i) := by
    simp_rw [mul_sub,Finset.sum_sub_distrib,← Finset.sum_mul,sum_count]
  rw [hR] at h
  have hll := average_log_radius_lower t
  unfold average at hll
  have hC : log (2*π)/2 < 1 := by
    have he : (27/10:ℝ)^2 < exp (2:ℝ) := by
      have h := pow_lt_pow_left₀ (show (27/10:ℝ)<exp 1 by linarith [exp_one_gt_d9])
        (by norm_num) (by decide : (2:ℕ) ≠ 0)
      simpa only [← exp_nat_mul,Nat.cast_ofNat,mul_one] using h
    have h := (log_lt_iff_lt_exp (by positivity : 0 < 2*π)).mpr
      ((show 2*π < (27/10:ℝ)^2 by linarith [pi_lt_d2]).trans he)
    linarith only [h]
  have hlog : log (v/2) < -3 := by
    have he : exp 3 < 27 := by
      simpa only [← exp_nat_mul,Nat.cast_ofNat,mul_one,show (3:ℝ)^3 = 27 by norm_num] using
        pow_lt_pow_left₀ exp_one_lt_three (exp_pos _).le (by decide : (3:ℕ) ≠ 0)
    apply (log_lt_iff_lt_exp (by positivity)).mpr
    rw [exp_neg,inv_eq_one_div]
    have h' := one_div_lt_one_div_of_lt (exp_pos (3:ℝ)) he
    linarith only [h',hv']
  linarith only [hh,h,hll,hC,hlog]

private def rationalLeft : Fin 6 → ℚ :=
  ![47824/1000000,828300/1000000,47379/1000000,
    162880/1000000,337914/1000000,326079611/1000000]

private def rationalRight : Fin 6 → ℚ :=
  ![36672/1000000,772301/1000000,47294/1000000,
    144816/1000000,322601/1000000,335645682/1000000]

private def rationalRadius (t : ℚ) (i : Fin 6) :=
  rationalLeft i + t*(rationalRight i-rationalLeft i)

private def pointLo (j : Fin 32) : ℚ := (j.val:ℚ)/32
private def pointHi (j : Fin 32) : ℚ := (j.val+1:ℚ)/32

private def radiiLo (j : Fin 32) (i : Fin 6) : ℚ :=
  min (rationalRadius (pointLo j) i) (rationalRadius (pointHi j) i)

private def radiiHi (j : Fin 32) (i : Fin 6) : ℚ :=
  max (rationalRadius (pointLo j) i) (rationalRadius (pointHi j) i)

private def ratAverage (f : Fin 6 → ℚ) := (∑ i, (counts i:ℚ)*f i)/16200001

private def logLo (r : ℚ) (n : ℕ) : ℚ :=
  let t := (r-1)/(r+1)
  2*(∑ i ∈ Finset.range n, t^(2*i+1)/(2*i+1))

private def logHi (r : ℚ) (n : ℕ) : ℚ :=
  let t := (r-1)/(r+1)
  logLo r n + 2*t^(2*n+1)/(1-t^2)

private theorem logLo_le {r : ℚ} (hr : 1 ≤ r) (n : ℕ) : (logLo r n:ℝ) ≤ log r := by
  have h := (W1Bounds.log_mem_Icc (show (1:ℝ) ≤ (r:ℝ) by exact_mod_cast hr) n).1
  unfold logLo
  push_cast
  exact h

private theorem logHi_ge {r : ℚ} (hr : 1 ≤ r) (n : ℕ) : log r ≤ (logHi r n:ℝ) := by
  have h := (W1Bounds.log_mem_Icc (show (1:ℝ) ≤ (r:ℝ) by exact_mod_cast hr) n).2
  unfold logHi logLo
  push_cast
  rwa [mul_add,← mul_div_assoc] at h

private def kernelLogUpper (j : Fin 32) (i : Fin 6) : ℚ :=
  if i = 5 then 18 else logHi (1+(radiiHi j i)^2/(891/1250)) 8

private def normalMomentLo (j : Fin 32) : ℚ := ratAverage (fun i ↦ (radiiLo j i)^2)

private def fixedHeightLo (j : Fin 32) : ℚ :=
  -1/22+logLo (25/9) 16-(13/4)*(ratAverage (kernelLogUpper j))

private def normalHeightHi (j : Fin 32) : ℚ :=
  -1/2+logHi (1/normalMomentLo j) 32/2

set_option maxRecDepth 100000 in
set_option maxHeartbeats 0 in
-- All operations in this certificate are rational.
private theorem early_cover_check :
    ∀ j : Fin 32, 0 < normalMomentLo j ∧ normalMomentLo j ≤ 1 ∧
      0 < fixedHeightLo j ∧ normalHeightHi j + 7/1000 < fixedHeightLo j := by
  decide +kernel

private theorem grid_cover {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) :
    ∃ j : Fin 32, (pointLo j:ℝ) ≤ t ∧ t ≤ (pointHi j:ℝ) := by
  let k := ⌊32*t⌋₊
  have hk : (k:ℝ) ≤ 32*t := Nat.floor_le (by linarith [ht.1])
  have hk' : 32*t < (k:ℝ)+1 := Nat.lt_floor_add_one _
  have hK : k ≤ 32 := by exact_mod_cast (show (k:ℝ) ≤ 32 by linarith only [hk,ht.2])
  let j : Fin 32 := ⟨min k 31,lt_of_le_of_lt (min_le_right _ _) (by decide)⟩
  refine ⟨j,?_⟩
  have h₀ : ((j.val:ℕ):ℝ) ≤ 32*t := by
    exact (Nat.cast_le.mpr (min_le_left _ _)).trans hk
  have h₁ : 32*t ≤ (j.val:ℝ)+1 := by
    by_cases h : k ≤ 31
    · change _ ≤ ((min k 31:ℕ):ℝ)+1
      rw [min_eq_left h]
      exact hk'.le
    · have h' : 31 ≤ k := Nat.le_of_lt (lt_of_not_ge h)
      change _ ≤ ((min k 31:ℕ):ℝ)+1
      rw [min_eq_right h']
      norm_num
      linarith only [ht.2]
  unfold pointLo pointHi
  push_cast
  exact ⟨by linarith only [h₀],by linarith only [h₁]⟩

private theorem rational_radius_cast (t : ℚ) (i : Fin 6) (ht : (t:ℝ) ∈ Icc 0 1) :
    (rationalRadius t i:ℝ) = radius t i := by
  have h : pathParameter (t:ℝ) = t := by unfold pathParameter; rw [max_eq_right ht.1,min_eq_right ht.2]
  unfold radius rationalRadius
  rw [h]
  push_cast
  have h₁ : (rationalLeft i:ℝ) = leftRadii i := by fin_cases i <;> norm_num [rationalLeft,leftRadii]
  have h₂ : (rationalRight i:ℝ) = rightRadii i := by fin_cases i <;> norm_num [rationalRight,rightRadii]
  rw [h₁,h₂]

private theorem radius_grid_bounds {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1)
    {j : Fin 32} (h₁ : (pointLo j:ℝ) ≤ t) (h₂ : t ≤ (pointHi j:ℝ)) (i : Fin 6) :
    (radiiLo j i:ℝ) ≤ radius t i ∧ radius t i ≤ (radiiHi j i:ℝ) ∧
      0 < (radiiLo j i:ℝ) := by
  have ha : (pointLo j:ℝ) ∈ Icc 0 1 := by
    refine ⟨?_,h₁.trans ht.2⟩
    unfold pointLo
    positivity
  have hb : (pointHi j:ℝ) ∈ Icc 0 1 := by
    refine ⟨ht.1.trans h₂,?_⟩
    have hj : (j.val:ℝ) < 32 := Nat.cast_lt.mpr j.isLt
    have hj' : (j.val:ℝ)+1 ≤ 32 := by
      exact_mod_cast (Nat.succ_le_of_lt j.isLt)
    unfold pointHi
    push_cast
    linarith only [hj']
  have hP (z : ℝ) (hz : z ∈ Icc (0:ℝ) 1) :
      radius z i = leftRadii i+z*(rightRadii i-leftRadii i) := by
    unfold radius pathParameter
    rw [max_eq_right hz.1,min_eq_right hz.2]
  unfold radiiLo radiiHi
  push_cast
  rw [rational_radius_cast _ i ha, rational_radius_cast _ i hb]
  refine ⟨?_,?_,lt_min (radius_pos _ i) (radius_pos _ i)⟩
  all_goals
    rw [hP _ ha,hP _ hb,hP _ ht]
    rcases le_total 0 (rightRadii i-leftRadii i) with hd | hd
    · first
      | exact (min_le_left _ _).trans (add_le_add_right (mul_le_mul_of_nonneg_right h₁ hd) _)
      | exact (add_le_add_right (mul_le_mul_of_nonneg_right h₂ hd) _).trans (le_max_right _ _)
    · first
      | exact (min_le_right _ _).trans (add_le_add_right (mul_le_mul_of_nonpos_right h₂ hd) _)
      | exact (add_le_add_right (mul_le_mul_of_nonpos_right h₁ hd) _).trans (le_max_left _ _)

private theorem average_cast (f : Fin 6 → ℚ) : (ratAverage f:ℝ) = average (fun i ↦ f i) := by
  unfold ratAverage average
  push_cast
  rfl

private theorem height_grid_bounds {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1)
    {j : Fin 32} (h₁ : (pointLo j:ℝ) ≤ t) (h₂ : t ≤ (pointHi j:ℝ)) :
    normalHeight t ≤ (normalHeightHi j:ℝ) ∧
      (fixedHeightLo j:ℝ) ≤ profile t (11/2) := by
  have hM := early_cover_check j
  have hlog (i : Fin 6) : log (1+q t i/(891/1250)) ≤ (kernelLogUpper j i:ℝ) := by
    by_cases hi : i = 5
    · unfold kernelLogUpper
      rw [if_pos hi]
      norm_num
      apply (log_le_iff_le_exp (by positivity [q_pos t i])).mpr
      have hq : q t i ≤ (336:ℝ)^2 :=
        pow_le_pow_left₀ (radius_pos t i).le ((radius_caps t).1 i) 2
      have he : (2:ℝ)^18 < exp (18:ℝ) := by
        simpa only [← exp_nat_mul,Nat.cast_ofNat,mul_one] using
          pow_lt_pow_left₀ exp_one_gt_two (by norm_num) (by decide : (18:ℕ) ≠ 0)
      exact (show 1+q t i/(891/1250) ≤ (2:ℝ)^18 by linarith only [hq]).trans he.le
    · unfold kernelLogUpper
      rw [if_neg hi]
      have hG := radius_grid_bounds ht h₁ h₂ i
      have hm : (0:ℝ) ≤ (radiiHi j i:ℝ) := (radius_pos t i).le.trans hG.2.1
      have he := logHi_ge (show (1:ℚ) ≤ 1+(radiiHi j i)^2/(891/1250) from
        le_add_of_nonneg_right (by positivity)) 8
      apply le_trans _ he
      push_cast
      apply log_le_log (by positivity [q_pos t i])
      exact add_le_add_right (div_le_div_of_nonneg_right (pow_le_pow_left₀ (radius_pos t i).le hG.2.1 2)
        (by norm_num : (0:ℝ) ≤ 891/1250)) 1
  have hnorm : (normalMomentLo j:ℝ) ≤ average (q t) := by
    unfold normalMomentLo
    rw [average_cast]
    apply average_mono
    intro i
    push_cast
    have h := radius_grid_bounds ht h₁ h₂ i
    exact pow_le_pow_left₀ h.2.2.le h.1 2
  have hnl : log ((normalMomentLo j):ℝ) ≤ log (average (q t)) :=
    log_le_log (by exact_mod_cast hM.1) hnorm
  have hni := logHi_ge
    ((one_le_div hM.1).mpr hM.2.1) 32
  push_cast at hni
  rw [one_div,log_inv] at hni
  have hA := Student2Inward.normalizer_ge_gaussian_sub (show (0:ℝ) < 11/2 by norm_num)
  have hl25 := logLo_le (show (1:ℚ) ≤ 25/9 by norm_num) 16
  have hlogS : log (25/9:ℝ) = -log (9/25:ℝ) := by
    rw [show (25/9:ℝ) = (9/25:ℝ)⁻¹ by norm_num, log_inv]
  push_cast at hl25
  rw [hlogS] at hl25
  have hLL := average_mono hlog
  have hF : relativeHeight t (11/2) (891/1250) ≤ profile t (11/2) := by
    have hv : (0:ℝ) < 11/2 := by norm_num
    have h : TDist.logLik (sample t) 0 (11/2) (9/25) ≤
        TDist.logLik (sample t) 0 (11/2) (optimalScale t (11/2)) :=
      scale_best t hv (show (9/25:ℝ) ∈ Ioi 0 by norm_num)
    rw [centered_log_equiv t hv (show (0:ℝ) < 9/25 by norm_num),profile_log t hv] at h
    norm_num at h ⊢
    linarith only [h]
  refine ⟨?_,le_trans ?_ hF⟩
  · unfold normalHeight normalHeightHi
    push_cast
    linarith only [hni, hnl]
  · unfold fixedHeightLo relativeHeight
    push_cast
    rw [average_cast, show (891/1250:ℝ)/(11/2) = (9/25:ℝ)^2 by norm_num,log_pow]
    linarith only [hA,hl25,hLL]

/-- The early finite shape strictly exceeds the uniform large-df
upper bound, and also exceeds zero, along the entire replicated path. -/
theorem early_shape_witness {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) :
    0 < profile t (11/2) ∧ normalHeight t+7/1000 < profile t (11/2) := by
  obtain ⟨j,h₁,h₂⟩ := grid_cover ht
  have h := height_grid_bounds ht h₁ h₂
  have hn := early_cover_check j
  have hpos : 0 < (fixedHeightLo j:ℝ) := by exact_mod_cast hn.2.2.1
  have hgap : (normalHeightHi j:ℝ)+7/1000 < (fixedHeightLo j:ℝ) := by
    have hc : ((normalHeightHi j+7/1000:ℚ):ℝ) < (fixedHeightLo j:ℝ) := by exact_mod_cast hn.2.2.2
    push_cast at hc
    exact hc
  exact ⟨hpos.trans_le h.2,(add_le_add_left h.1 _).trans_lt (hgap.trans_le h.2)⟩

private def clippedProfile (t v : ℝ) := profile t (max v 2)

def earlyShapes : Set ℝ := Icc 2 30
def lateShapes : Set ℝ := Icc 30 4000000

/-- The exact Student crossing is the least equality of the two specified
compact profile heights. -/
@[no_expose] def tStar : ℝ := sInf {t ∈ Icc (0:ℝ) 1 |
  sSup (clippedProfile t '' earlyShapes) = sSup (clippedProfile t '' lateShapes)}

/-- The interval and tail comparisons needed to turn the specified
Student sample path into the joint witness. -/
private structure ProfileComparisons : Prop where
  separator : ∀ t ∈ Icc (0:ℝ) 1, profile t 30 < profile t 158
  left : ∀ v ∈ lateShapes, profile 0 v < profile 0 (11/2)
  right : ∀ v ∈ earlyShapes, profile 1 v < profile 1 158
  middle : ∀ t ∈ Icc (0:ℝ) 1, ∀ v ∈ Ioo (1/20:ℝ) 2,
    profile t v < profile t (11/2)


/-! ## Interval certificates for the two Student profile branches -/

private structure Bounds where
  lo : ℚ
  hi : ℚ

private def Contains (B : Bounds) (x : ℝ) : Prop :=
  (B.lo : ℝ) ≤ x ∧ x ≤ (B.hi : ℝ)

private def point (x : ℚ) : Bounds := ⟨x,x⟩

private theorem point_contains (x : ℚ) : Contains (point x) x := ⟨le_rfl,le_rfl⟩

private def add (A B : Bounds) : Bounds := ⟨A.lo+B.lo,A.hi+B.hi⟩

private theorem add_contains {A B : Bounds} {x y : ℝ} (hx : Contains A x) (hy : Contains B y) :
    Contains (add A B) (x+y) := by
  unfold Contains add
  push_cast
  exact ⟨add_le_add hx.1 hy.1, add_le_add hx.2 hy.2⟩

private def neg (A : Bounds) : Bounds := ⟨-A.hi,-A.lo⟩

private theorem neg_contains {A : Bounds} {x : ℝ} (hx : Contains A x) : Contains (neg A) (-x) := by
  unfold Contains neg
  push_cast
  exact ⟨neg_le_neg hx.2,neg_le_neg hx.1⟩

private def sub (A B : Bounds) : Bounds := add A (neg B)

private theorem sub_contains {A B : Bounds} {x y : ℝ} (hx : Contains A x) (hy : Contains B y) :
    Contains (sub A B) (x-y) := by
  rw [sub_eq_add_neg]
  exact add_contains hx (neg_contains hy)

private def scale (k : ℚ) (A : Bounds) : Bounds :=
  if 0 ≤ k then ⟨k*A.lo,k*A.hi⟩ else ⟨k*A.hi,k*A.lo⟩

private theorem scale_contains (k : ℚ) {A : Bounds} {x : ℝ} (hx : Contains A x) :
    Contains (scale k A) ((k:ℝ)*x) := by
  unfold Contains scale
  split
  · rename_i hk
    push_cast
    have hk' : (0:ℝ) ≤ (k:ℝ) := by exact_mod_cast hk
    exact ⟨mul_le_mul_of_nonneg_left hx.1 hk',mul_le_mul_of_nonneg_left hx.2 hk'⟩
  · rename_i hk
    push_cast
    have hk' : (k:ℝ) ≤ 0 := by exact_mod_cast (le_of_not_ge hk)
    exact ⟨mul_le_mul_of_nonpos_left hx.2 hk',mul_le_mul_of_nonpos_left hx.1 hk'⟩

private def mulByNonnegative (A B : Bounds) : Bounds :=
  ⟨min (A.lo*B.lo) (A.lo*B.hi), max (A.hi*B.lo) (A.hi*B.hi)⟩

private theorem mulByNonnegative_contains {A B : Bounds} {x y : ℝ} (hx : Contains A x)
    (hy : Contains B y) (hy' : 0 ≤ y) : Contains (mulByNonnegative A B) (x*y) := by
  unfold Contains mulByNonnegative
  push_cast
  constructor
  · apply le_trans _ (mul_le_mul_of_nonneg_right hx.1 hy')
    rcases le_or_gt (0:ℝ) (A.lo:ℝ) with h | h
    · exact (min_le_left _ _).trans (mul_le_mul_of_nonneg_left hy.1 h)
    · exact (min_le_right _ _).trans (mul_le_mul_of_nonpos_left hy.2 h.le)
  · apply (mul_le_mul_of_nonneg_right hx.2 hy').trans
    rcases le_or_gt (0:ℝ) (A.hi:ℝ) with h | h
    · exact (mul_le_mul_of_nonneg_left hy.2 h).trans (le_max_right _ _)
    · exact (mul_le_mul_of_nonpos_left hy.1 h.le).trans (le_max_left _ _)

private def inv (B : Bounds) : Bounds := ⟨B.hi⁻¹,B.lo⁻¹⟩

private theorem inv_contains {B : Bounds} {y : ℝ} (hy : Contains B y) (h : 0 < B.lo) :
    Contains (inv B) y⁻¹ := by
  unfold Contains inv
  push_cast
  have hlo : 0 < (B.lo:ℝ) := by exact_mod_cast h
  have hy0 := hlo.trans_le hy.1
  exact ⟨(inv_le_inv₀ (hy0.trans_le hy.2) hy0).mpr hy.2,
    (inv_le_inv₀ hy0 hlo).mpr hy.1⟩

private def divide (A B : Bounds) : Bounds := mulByNonnegative A (inv B)

private theorem divide_contains {A B : Bounds} {x y : ℝ} (hx : Contains A x) (hy : Contains B y)
    (h : 0 < B.lo) : Contains (divide A B) (x/y) := by
  rw [div_eq_mul_inv]
  exact mulByNonnegative_contains hx (inv_contains hy h)
    (inv_nonneg.mpr ((show 0 < (B.lo:ℝ) by exact_mod_cast h).trans_le hy.1).le)

private def logPoint (r : ℚ) : Bounds :=
  ⟨CT1LogReplay.logLower r,CT1LogReplay.logUpper r⟩

private theorem logPoint_contains {r : ℚ} (hr : 0 < r) : Contains (logPoint r) (log (r:ℝ)) :=
  ⟨CT1LogReplay.logLower_le hr.le,CT1LogReplay.le_logUpper hr.le⟩

private def logRange (B : Bounds) : Bounds := ⟨(logPoint B.lo).lo,(logPoint B.hi).hi⟩

private theorem logRange_contains {B : Bounds} {x : ℝ} (hx : Contains B x) (h : 0 < B.lo) :
    Contains (logRange B) (log x) := by
  have h₀ : 0 < (B.lo:ℝ) := by exact_mod_cast h
  have h₁ : 0 < x := h₀.trans_le hx.1
  have h₂ : 0 < B.hi := by exact_mod_cast (h₁.trans_le hx.2)
  exact ⟨(logPoint_contains h).1.trans (log_le_log h₀ hx.1),
    (log_le_log h₁ hx.2).trans (logPoint_contains h₂).2⟩

private def cover (check : ℚ → ℚ → Bool) (lo hi : ℚ) : ℕ → Bool
  | 0 => check lo hi
  | n+1 =>
    if check lo hi then true else
      let mid := (lo+hi)/2
      cover check lo mid n && cover check mid hi n

private theorem cover_sound {check : ℚ → ℚ → Bool} {P : ℝ → Prop}
    (hs : ∀ lo hi : ℚ, check lo hi = true →
      ∀ x ∈ Icc (lo:ℝ) (hi:ℝ), P x)
    {lo hi : ℚ} {n : ℕ} (h : cover check lo hi n = true) :
    ∀ x ∈ Icc (lo:ℝ) (hi:ℝ), P x := by
  induction n generalizing lo hi with
  | zero => exact hs lo hi h
  | succ n ih =>
    rw [cover] at h
    split at h
    · exact hs lo hi ‹check lo hi = true›
    · simp only [Bool.and_eq_true] at h
      intro x hx
      rcases le_or_gt x (((lo+hi)/2:ℚ):ℝ) with hx' | hx'
      · exact ih h.1 x ⟨hx.1,hx'⟩
      · exact ih h.2 x ⟨hx'.le,hx.2⟩


private def gammaIncrement (v : ℝ) :=
  ∫ t in Ioi (0 : ℝ), exp (-v*t)/(1+exp (-t))

private theorem shape_partial (t : ℝ) {v z : ℝ} (hv : 0 < v) (hz : 0 < z) :
    HasDerivAt (fun g ↦ relativeHeight t g z)
      (gammaIncrement v-average (fun i ↦ log (1+q t i/z))/2) v := by
  let J := fun g : ℝ ↦ log (Gamma ((g+1)/2))-log (Gamma (g/2))
  let C := log 2/2-log z/2
  let L := average (fun i ↦ log (1+q t i/z))
  have hJ : HasDerivAt J (gammaIncrement v) v :=
    Student2Half.log_gamma_half_step_derivative hv
  have hL : HasDerivAt (fun g : ℝ ↦ (g+1)/2*L) (L/2) v := by
    simpa only [id_eq,one_div,one_mul,div_eq_mul_inv,mul_comm] using
      (((hasDerivAt_id v).add_const 1).div_const 2).mul_const L
  have h := (hJ.add_const C).sub hL
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hv] with g hg
  change relativeHeight t g z = J g+C-(g+1)/2*L
  unfold relativeHeight TDist.logNormalizer J C L
  rw [log_mul hg.ne' pi_pos.ne',log_mul two_ne_zero pi_pos.ne',log_div hz.ne' hg.ne']
  ring

private theorem gamma_deriv_form {v : ℝ} (hv : 0 < v) :
    deriv TDist.logNormalizer v = gammaIncrement v-1/(2*v) := by
  have h := ((hasDerivAt_id v).mul_const π).log (mul_pos hv pi_pos).ne'
  have h' : HasDerivAt (fun u : ℝ ↦ log (u*π)/2) (1/(2*v)) v := by
    convert h.div_const 2 using 1
    · rfl
    · simp only [id_eq]
      field_simp [pi_ne_zero]
      <;> ring
  exact ((Student2Half.log_gamma_half_step_derivative hv).sub h').deriv

private theorem gamma_descended {v : ℝ} (hv : 0 < v) (j : ℕ) :
    let r := v+2*j
    let s := ∑ i ∈ Finset.range j, 1/((v+2*i)*(v+2*i+1))
    1/(2*r)+1/(4*r^2)-1/(8*r^4)+s ≤ gammaIncrement v ∧
      gammaIncrement v ≤ 1/(2*r)+1/(4*r^2)+s := by
  intro r s
  have h (k : ℕ) : gammaIncrement v =
      gammaIncrement (v+2*k)+∑ i ∈ Finset.range k, 1/((v+2*i)*(v+2*i+1)) := by
    induction k with
    | zero => simp
    | succ k ih =>
      rw [ih, Finset.sum_range_succ, Nat.cast_succ,
        show v+2*((k:ℝ)+1) = v+2*k+2 by ring]
      have hs : gammaIncrement (v+2*k) =
          gammaIncrement (v+2*k+2)+1/((v+2*k)*(v+2*k+1)) :=
        Student2Inward.gamma_half_step_score_recurrence (by positivity)
      rw [hs]
      ring
  have hr : 0 < r := by unfold r; positivity
  have hL := Student2Half.student_log_normalizer_score_cubic_lower hr
  have hU := (Student2Half.student_log_normalizer_score_bounds hr).2
  rw [gamma_deriv_form hr] at hL hU
  have he : gammaIncrement v = gammaIncrement r+s := h j
  exact ⟨by linarith only [he,hL],by linarith only [he,hU]⟩

private theorem value_at_width_le {t v z : ℝ} (hv : 0 < v) (hz : 0 < z) :
    relativeHeight t v z ≤ profile t v := by
  let a := sqrt (z/v)
  have ha : 0 < a := sqrt_pos.mpr (div_pos hz hv)
  have he : v*a^2=z := by
    unfold a
    rw [sq_sqrt (div_nonneg hz.le hv.le)]
    field_simp
  have h : TDist.logLik (sample t) 0 v a ≤ TDist.logLik (sample t) 0 v (optimalScale t v) :=
    scale_best t hv (show a ∈ Ioi 0 from ha)
  rw [centered_log_equiv t hv ha,he,profile_log t hv] at h
  linarith only [h]

private theorem shape_cell_mono {t l h : ℝ} (hl : 0 < l)
    (check : ∀ x ∈ Icc l h, ∀ y ∈ Icc l h, 0 ≤ gammaIncrement x -
      average (fun i ↦ log (1+q t i/width t y))/2) :
    MonotoneOn (profile t) (Icc l h) := by
  intro x hx y hy hxy
  let z := width t x
  have hx0 : 0 < x := hl.trans_le hx.1
  have hz : 0 < z := (width_spec t hx0).1
  have hh (v : ℝ) (hv : v ∈ Icc l h) :
      HasDerivAt (fun u ↦ relativeHeight t u z)
        (gammaIncrement v-average (fun i ↦ log (1+q t i/z))/2) v :=
    shape_partial t (hl.trans_le hv.1) hz
  have hm : MonotoneOn (fun u ↦ relativeHeight t u z) (Icc l h) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc l h)
      (fun v hv ↦ (hh v hv).continuousAt.continuousWithinAt)
      (fun v hv ↦ (hh v (interior_subset hv)).differentiableAt.differentiableWithinAt)
    intro v hv
    rw [(hh v (interior_subset hv)).deriv]
    exact check v (interior_subset hv) x hx
  exact (hm hx hy hxy).trans (value_at_width_le (hl.trans_le hy.1) hz)

private theorem gamma_antitone {l r : ℝ} (hl : 0 < l) (hlr : l ≤ r) :
    gammaIncrement r ≤ gammaIncrement l := by
  have hw {v : ℝ} (hv : 0 < v) :
      IntegrableOn (fun t ↦ exp (-v*t)/(1+exp (-t))) (Ioi 0) := by
    refine (integrableOn_exp_mul_Ioi (a := -v) (neg_neg_of_pos hv) (0:ℝ)).mono' ?_ ?_
    · apply Continuous.aestronglyMeasurable
      apply Continuous.div (by fun_prop) (by fun_prop)
      intro t
      positivity
    · exact ae_of_all _ fun t ↦ by
        rw [Real.norm_of_nonneg (by positivity)]
        exact div_le_self (exp_pos _).le (by linarith [exp_pos (-t)])
  unfold gammaIncrement
  apply setIntegral_mono_on (hw (hl.trans_le hlr)) (hw hl) measurableSet_Ioi
  intro t ht
  apply div_le_div_of_nonneg_right _ (by positivity)
  exact exp_le_exp.mpr (mul_le_mul_of_nonneg_right (neg_le_neg hlr) (show 0 ≤ t from ht.le))

private def sumBounds {ι : Type*} (s : Finset ι) (f : ι → Bounds) : Bounds :=
  ⟨∑ i ∈ s, (f i).lo,∑ i ∈ s, (f i).hi⟩

private theorem sum_bounds_contains {ι : Type*} (s : Finset ι) {f : ι → Bounds} {v : ι → ℝ}
    (h : ∀ i ∈ s, Contains (f i) (v i)) : Contains (sumBounds s f) (∑ i ∈ s, v i) := by
  unfold Contains sumBounds
  push_cast
  exact ⟨Finset.sum_le_sum fun i hi ↦ (h i hi).1,Finset.sum_le_sum fun i hi ↦ (h i hi).2⟩

private def avgBounds (f : Fin 6 → Bounds) : Bounds :=
  scale (1/16200001) (sumBounds Finset.univ fun i ↦ scale (counts i) (f i))

private theorem avg_bounds_contains {f : Fin 6 → Bounds} {v : Fin 6 → ℝ}
    (h : ∀ i, Contains (f i) (v i)) : Contains (avgBounds f) (average v) := by
  unfold avgBounds average
  have hh := scale_contains (1/16200001)
    (sum_bounds_contains Finset.univ fun i _ ↦ scale_contains (counts i) (h i))
  have he : ((↑(1/16200001:ℚ):ℝ))*(∑ i, (counts i:ℝ)*v i) =
      (∑ i, (counts i:ℝ)*v i)/16200001 := by push_cast; ring
  change Contains _ (((↑(1/16200001:ℚ)):ℝ)*(∑ i, (counts i:ℝ)*v i)) at hh
  rwa [he] at hh

private def descent (v : ℚ) : ℕ := if 80 ≤ v then 0 else 40

private def descendedNormalizer (v : ℚ) : Bounds :=
  let j := descent v
  let r := v+2*j
  let terms := sumBounds (Finset.range j) fun i ↦
    scale (1/2) (logPoint (1+1/((v+2*i)*(v+2*i+2))))
  sub ⟨-1/(4*r),-1/(4*r)+1/(24*r^3)⟩ terms

private theorem descended_normalizer_contains {v : ℚ} (hv : 0 < v) :
    Contains (descendedNormalizer v) (TDist.logNormalizer v+log (2*π)/2) := by
  let j := descent v
  let r := v+2*j
  let H := fun i : ℕ ↦ 1+1/((v+2*i)*(v+2*i+2))
  let L := sumBounds (Finset.range j) (fun i ↦ scale (1/2) (logPoint (H i)))
  have hL := sum_bounds_contains (Finset.range j) (fun i _ ↦
    scale_contains (1/2) (logPoint_contains (r := H i) (by unfold H; positivity)))
  have hc (i : ℕ) : ((↑(1/2:ℚ)):ℝ)*log ((H i:ℚ):ℝ) =
      log (1+1/(((v:ℝ)+2*i)*((v:ℝ)+2*i+2)))/2 := by
    unfold H
    push_cast
    ring
  change (L.lo:ℝ) ≤ _ ∧ _ ≤ (L.hi:ℝ) at hL
  simp_rw [hc] at hL
  have hp : (0:ℝ) < v := by exact_mod_cast hv
  have h := Student2Inward.normalizer_descended_bounds hp j
  dsimp only at h
  unfold Contains
  change ((-1/(4*r)+ -L.hi:ℚ):ℝ) ≤ _ ∧ _ ≤ ((-1/(4*r)+1/(24*r^3)+ -L.lo:ℚ):ℝ)
  unfold r
  push_cast
  simp only [neg_div]
  exact ⟨by linarith only [h.1,hL.2],by linarith only [h.2,hL.1]⟩

private def descendedGamma (v : ℚ) : Bounds :=
  let j := descent v
  let r := v+2*j
  let sum := ∑ i ∈ Finset.range j, (1:ℚ)/((v+2*i)*(v+2*i+1))
  ⟨1/(2*r)+1/(4*r^2)-1/(8*r^4)+sum,1/(2*r)+1/(4*r^2)+sum⟩

private theorem descended_gamma_contains {v : ℚ} (hv : 0 < v) :
    Contains (descendedGamma v) (gammaIncrement v) := by
  unfold Contains descendedGamma
  push_cast
  exact gamma_descended (by exact_mod_cast hv) (descent v)

private def ratScore (v z : ℚ) (q : Fin 6 → ℚ) :=
  (v+1)*ratAverage (fun i ↦ q i/(q i+z))-1

-- The fixed-point score only proposes endpoints. The rational signs in
-- widthBoxCheck are the proof conditions for the real width enclosure.
private def widthUnit : ℕ := 10^20

private def proposalTerm (q z w : ℕ) : ℕ := w * (q * 10^24 / (q + z))

private def proposalScore (q : Fin 6 → ℕ) (z : ℕ) : ℕ :=
  proposalTerm (q 0) z 300000 + proposalTerm (q 1) z 4000000 +
    proposalTerm (q 2) z 4000000 + proposalTerm (q 3) z 4800000 +
    proposalTerm (q 4) z 3100000 + proposalTerm (q 5) z 1

private def widthProposals (num den : ℕ) (q : Fin 6 → ℕ) : ℕ → ℕ → ℕ → ℕ
  | l,r,0 => (l+r)/2
  | l,r,k+1 =>
    if r ≤ l+1 then l else
      let m := (l+r)/2
      if den*16200001*10^24 ≤ (num+den)*proposalScore q m
      then widthProposals num den q m r k
      else widthProposals num den q l m k

private def proposedWidth (v : ℚ) (q : Fin 6 → ℚ) : Bounds :=
  let Q : Fin 6 → ℕ := fun i ↦ (⌊(widthUnit:ℚ)*q i⌋ : ℤ).toNat
  let z := widthProposals v.num.toNat v.den Q 0 (10^33) 120
  let c := (z:ℚ)/widthUnit
  ⟨c*(9999999999/10000000000),c*(10000000001/10000000000)⟩

private def widthBox (al ah : ℚ) (ql qh : Fin 6 → ℚ) : Bounds :=
  ⟨(proposedWidth al ql).lo,(proposedWidth ah qh).hi⟩

private def widthBoxCheck (al ah : ℚ) (ql qh : Fin 6 → ℚ) : Prop :=
  let z := widthBox al ah ql qh
  0 < z.lo ∧ 0 < z.hi ∧ 0 ≤ ratScore al z.lo ql ∧ ratScore ah z.hi qh ≤ 0

private instance (al ah : ℚ) (ql qh : Fin 6 → ℚ) :
    Decidable (widthBoxCheck al ah ql qh) := by unfold widthBoxCheck; infer_instance

private theorem width_box_contains {t v : ℝ} {al ah : ℚ} {ql qh : Fin 6 → ℚ}
    (hal : 0 < al) (hv : v ∈ Icc (al:ℝ) (ah:ℝ)) (hq : ∀ i, 0 < ql i ∧
      (ql i:ℝ) ≤ q t i ∧ q t i ≤ (qh i:ℝ))
    (h : widthBoxCheck al ah ql qh) : Contains (widthBox al ah ql qh) (width t v) := by
  let Z := widthBox al ah ql qh
  have hv0 : 0 < v := (show (0:ℝ) < al by exact_mod_cast hal).trans_le hv.1
  have hzL : (0:ℝ) < Z.lo := by exact_mod_cast h.1
  have hzU : (0:ℝ) < Z.hi := by exact_mod_cast h.2.1
  have rc (a z : ℚ) (Q : Fin 6 → ℚ) :
      (ratScore a z Q:ℝ) = ((a:ℝ)+1)*average (fun i ↦ (Q i:ℝ)/((Q i:ℝ)+z))-1 := by
    unfold ratScore ratAverage average
    push_cast
    rfl
  have cmp (z x y : ℝ) (hz : 0 < z) (hx : 0 ≤ x) (hxy : x ≤ y) :
      x/(x+z) ≤ y/(y+z) := by
    apply (div_le_div_iff₀ (by positivity) (by positivity [hx.trans hxy])).mpr
    nlinarith only [mul_le_mul_of_nonneg_right hxy hz.le]
  have hlo0 : 0 ≤ (ratScore al Z.lo ql:ℝ) := by exact_mod_cast h.2.2.1
  have hhi0 : (ratScore ah Z.hi qh:ℝ) ≤ 0 := by exact_mod_cast h.2.2.2
  rw [rc] at hlo0 hhi0
  have hlo : 0 ≤ score t v Z.lo := by
    refine hlo0.trans (sub_le_sub_right (mul_le_mul (add_le_add_left hv.1 1) ?_ ?_
      (by positivity : 0 ≤ v+1)) _)
    · apply average_mono
      intro i
      exact cmp Z.lo (ql i) (q t i) hzL (by exact_mod_cast (hq i).1.le) (hq i).2.1
    · rw [← average_const (0:ℝ)]
      apply average_mono
      intro i
      have hqi : 0 < (ql i:ℝ) := by exact_mod_cast (hq i).1
      exact div_nonneg hqi.le (add_pos hqi hzL).le
  have hhi : score t v Z.hi ≤ 0 := by
    refine (sub_le_sub_right (mul_le_mul (add_le_add_left hv.2 1) ?_ ?_
      (by linarith [hv.2])) _).trans hhi0
    · apply average_mono
      intro i
      exact cmp Z.hi (q t i) (qh i) hzU (q_pos t i).le (hq i).2.2
    · rw [← average_const (0:ℝ)]
      apply average_mono
      intro i
      exact div_nonneg (q_pos t i).le (add_pos (q_pos t i) hzU).le
  exact width_enclosure hv0 hzL.le hzU.le hlo hhi

private def radiusBox (l r : ℚ) (i : Fin 6) : Bounds :=
  ⟨min (rationalRadius l i) (rationalRadius r i),max (rationalRadius l i) (rationalRadius r i)⟩

private def qBox (l r : ℚ) (i : Fin 6) : Bounds :=
  let I := radiusBox l r i
  ⟨I.lo^2,I.hi^2⟩

private theorem affine_eq {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) (i : Fin 6) :
    radius t i = leftRadii i+t*(rightRadii i-leftRadii i) := by
  unfold radius pathParameter
  rw [max_eq_right ht.1,min_eq_right ht.2]

private theorem radius_box_contains {l r : ℚ} {t : ℝ} (hl : 0 ≤ l) (hr : r ≤ 1)
    (ht : t ∈ Icc (l:ℝ) (r:ℝ)) (i : Fin 6) :
    0 < (radiusBox l r i).lo ∧ Contains (radiusBox l r i) (radius t i) := by
  have hl' : (l:ℝ) ∈ Icc (0:ℝ) 1 :=
    ⟨by exact_mod_cast hl, ht.1.trans (ht.2.trans (by exact_mod_cast hr))⟩
  have hr' : (r:ℝ) ∈ Icc (0:ℝ) 1 := ⟨hl'.1.trans (ht.1.trans ht.2),by exact_mod_cast hr⟩
  have ht' : t ∈ Icc (0:ℝ) 1 := ⟨hl'.1.trans ht.1,ht.2.trans hr'.2⟩
  have H : 0 < ((radiusBox l r i).lo:ℝ) ∧ Contains (radiusBox l r i) (radius t i) := by
    unfold Contains radiusBox
    push_cast
    rw [rational_radius_cast l i hl',rational_radius_cast r i hr']
    refine ⟨lt_min (radius_pos _ i) (radius_pos _ i),?_⟩
    rw [affine_eq hl',affine_eq hr',affine_eq ht']
    rcases le_total 0 (rightRadii i-leftRadii i) with hd | hd
    · exact ⟨(min_le_left _ _).trans (add_le_add_right (mul_le_mul_of_nonneg_right ht.1 hd) _),
        (add_le_add_right (mul_le_mul_of_nonneg_right ht.2 hd) _).trans (le_max_right _ _)⟩
    · exact ⟨(min_le_right _ _).trans (add_le_add_right (mul_le_mul_of_nonpos_right ht.2 hd) _),
        (add_le_add_right (mul_le_mul_of_nonpos_right ht.1 hd) _).trans (le_max_left _ _)⟩
  exact ⟨by exact_mod_cast H.1,H.2⟩

private theorem q_box_contains {l r : ℚ} {t : ℝ} (hl : 0 ≤ l) (hr : r ≤ 1)
    (ht : t ∈ Icc (l:ℝ) (r:ℝ)) (i : Fin 6) :
    0 < (qBox l r i).lo ∧ Contains (qBox l r i) (q t i) := by
  have h := radius_box_contains hl hr ht i
  have hl0 : 0 < ((radiusBox l r i).lo:ℝ) := by exact_mod_cast h.1
  refine ⟨pow_pos h.1 _,?_⟩
  unfold Contains qBox q
  push_cast
  exact ⟨pow_le_pow_left₀ hl0.le h.2.1 _,pow_le_pow_left₀ (radius_pos t i).le h.2.2 _⟩

private def logKernels (Q : Fin 6 → Bounds) (Z : Bounds) : Bounds :=
  avgBounds fun i ↦ logRange (add (point 1) (divide (Q i) Z))

private theorem lower_divide_pos {A B : Bounds} {y : ℝ}
    (hx : 0 < A.lo) (hy : 0 < B.lo) (hb : Contains B y) :
    0 < (divide A B).lo := by
  have hle : B.lo ≤ B.hi := by exact_mod_cast hb.1.trans hb.2
  have hhi := hy.trans_le hle
  unfold divide mulByNonnegative inv
  exact lt_min (mul_pos hx (inv_pos.mpr hhi)) (mul_pos hx (inv_pos.mpr hy))

private theorem log_kernels_contains {Q : Fin 6 → Bounds} {Z : Bounds} {q : Fin 6 → ℝ} {z : ℝ}
    (hQ : ∀ i, 0 < (Q i).lo ∧ Contains (Q i) (q i))
    (hZ₀ : 0 < Z.lo) (hZ : Contains Z z) :
    Contains (logKernels Q Z) (average (fun i ↦ log (1+q i/z))) := by
  apply avg_bounds_contains
  intro i
  have hp : 0 < (add (point 1) (divide (Q i) Z)).lo :=
    add_pos one_pos (lower_divide_pos (hQ i).1 hZ₀ hZ)
  apply logRange_contains _ hp
  exact add_contains (show Contains (point 1) (1:ℝ) by simpa only [Rat.cast_one] using point_contains 1)
    (divide_contains (hQ i).2 hZ hZ₀)

private def profileBox (v : ℚ) (Q : Fin 6 → Bounds) : Bounds :=
  let Z := widthBox v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  sub (sub (descendedNormalizer v) (scale (1/2) (logRange (divide Z (point v)))))
    (scale ((v+1)/2) (logKernels Q Z))

private theorem profile_box_contains {t : ℝ} {v : ℚ} {Q : Fin 6 → Bounds} (hv : 0 < v)
    (hQ : ∀ i, 0 < (Q i).lo ∧ Contains (Q i) (q t i))
    (hC : widthBoxCheck v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)) :
    Contains (profileBox v Q) (profile t v) := by
  let Z := widthBox v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  have hW := width_box_contains hv (t := t) (v := (v:ℝ)) ⟨le_rfl,le_rfl⟩ hQ hC
  have hv' : 0 < (point v).lo := hv
  have hd := divide_contains hW (point_contains v) hv'
  have hL := logRange_contains hd (lower_divide_pos hC.1 hv' (point_contains v))
  have hP := sub_contains (sub_contains (descended_normalizer_contains hv) (scale_contains (1/2) hL))
    (scale_contains ((v+1)/2) (log_kernels_contains hQ hC.1 hW))
  push_cast at hP
  have hh : (1/2:ℝ)*log (width t v/v) = log (width t v/v)/2 := by ring
  rw [hh] at hP
  exact hP

private def slopeDelta (i : Fin 6) : ℝ := rightRadii i-leftRadii i

private def rawRadius (t : ℝ) (i : Fin 6) : ℝ := leftRadii i+t*slopeDelta i

private def rawHeight (t v z : ℝ) : ℝ :=
  TDist.logNormalizer v+log (2*π)/2-log (z/v)/2 -
    (v+1)/2*average (fun i ↦ log (1+(rawRadius t i)^2/z))

private def pathScore (t v z : ℝ) : ℝ :=
  -(v+1)*average (fun i ↦ rawRadius t i*slopeDelta i/(z+(rawRadius t i)^2))

private theorem raw_height_eq {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) (v z : ℝ) :
    rawHeight t v z = relativeHeight t v z := by
  unfold rawHeight relativeHeight q rawRadius slopeDelta
  simp only [affine_eq ht]

private theorem path_partial (t v : ℝ) {z : ℝ} (hz : 0 < z) :
    HasDerivAt (fun x ↦ rawHeight x v z) (pathScore t v z) t := by
  let W (x : ℝ) (i : Fin 6) := log (1+(rawRadius x i)^2/z)
  let D (i : Fin 6) := rawRadius t i*slopeDelta i/(z+(rawRadius t i)^2)
  have hw (i : Fin 6) : HasDerivAt (fun x ↦ W x i) (2*D i) t := by
    have hr : HasDerivAt (fun x ↦ rawRadius x i) (slopeDelta i) t := by
      have h := ((hasDerivAt_id t).mul_const (slopeDelta i)).const_add (leftRadii i)
      simpa only [rawRadius,id_eq,one_mul] using h
    have hp : 0 < 1+(rawRadius t i)^2/z := by positivity
    have h := (((hr.pow 2).div_const z).const_add 1).log hp.ne'
    convert h using 1
    simp only [D,Pi.pow_apply]
    field_simp [show z+(rawRadius t i)^2 ≠ 0 by positivity]
    <;> ring
  have ha : HasDerivAt (fun x ↦ average (W x)) (2*average D) t := by
    unfold average
    have h := HasDerivAt.fun_sum (u := (Finset.univ : Finset (Fin 6)))
      (fun i _ ↦ (hw i).const_mul (counts i:ℝ))
    convert h.div_const 16200001 using 1
    simp_rw [mul_left_comm (↑(counts _):ℝ) 2, ← Finset.mul_sum, mul_div_assoc]
  convert ((ha.const_mul ((v+1)/2)).const_sub
    (TDist.logNormalizer v+log (2*π)/2-log (z/v)/2)) using 1
  · rfl
  · unfold pathScore D
    ring

private theorem slope_delta_cast (i : Fin 6) :
    ((rationalRight i-rationalLeft i:ℚ):ℝ) = slopeDelta i := by
  fin_cases i <;> norm_num [rationalRight,rationalLeft,slopeDelta,rightRadii,leftRadii]

private def pathSlopeBox (v a b : ℚ) (Z : Bounds) : Bounds :=
  scale (-(v+1)) (avgBounds fun i ↦ divide
    (scale (rationalRight i-rationalLeft i) (radiusBox a b i)) (add Z (qBox a b i)))

private theorem path_slope_contains {v a b : ℚ} {t z : ℝ} {Z : Bounds}
    (ha : 0 ≤ a) (hb : b ≤ 1) (ht : t ∈ Icc (a:ℝ) (b:ℝ))
    (hZ : Contains Z z) (hz : 0 < Z.lo) :
    Contains (pathSlopeBox v a b Z) (pathScore t v z) := by
  have hRt : t ∈ Icc (0:ℝ) 1 :=
    ⟨(show 0 ≤ (a:ℝ) by exact_mod_cast ha).trans ht.1,
      ht.2.trans (by exact_mod_cast hb)⟩
  have hs : ∀ i : Fin 6, rawRadius t i = radius t i := fun i ↦ (affine_eq hRt i).symm
  have hc (i : Fin 6) := radius_box_contains ha hb ht i
  have hq (i : Fin 6) := q_box_contains ha hb ht i
  unfold pathSlopeBox pathScore
  have hh := scale_contains (-(v+1)) (avg_bounds_contains (fun i ↦
    divide_contains (scale_contains (rationalRight i-rationalLeft i) (hc i).2)
      (add_contains hZ (hq i).2) (add_pos hz (hq i).1)))
  push_cast at hh
  simp_rw [hs]
  have he (i : Fin 6) :
      (↑(rationalRight i)-↑(rationalLeft i):ℝ) = slopeDelta i := by
    simpa only [Rat.cast_sub] using slope_delta_cast i
  simp_rw [he, mul_comm (slopeDelta _) (radius t _), q] at hh
  exact hh

private def maxAbs (B : Bounds) : ℚ := max (-B.lo) B.hi

private theorem abs_from_bounds {D : Bounds} {x : ℝ} (h : Contains D x) :
    |x| ≤ (maxAbs D:ℝ) := by
  unfold maxAbs
  push_cast
  exact abs_le.mpr ⟨neg_le.mp ((neg_le_neg h.1).trans (le_max_left _ _)),
    h.2.trans (le_max_right _ _)⟩

private def checkPoint (v : ℚ) (Q : Fin 6 → Bounds) : Prop :=
  widthBoxCheck v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)

private instance (v : ℚ) (Q : Fin 6 → Bounds) : Decidable (checkPoint v Q) := by
  unfold checkPoint
  infer_instance

private def pathGapCheck (v w a b : ℚ) : Prop :=
  let m := (a+b)/2
  let M := qBox m m
  let Q := qBox a b
  let Zv := widthBox v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  let Zw := widthBox w w (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  let D := sub (pathSlopeBox v a b Zv) (pathSlopeBox w a b Zw)
  0 ≤ a ∧ b ≤ 1 ∧ checkPoint v M ∧ checkPoint w M ∧ checkPoint v Q ∧ checkPoint w Q ∧
    maxAbs D*((b-a)/2) < (profileBox v M).lo-(profileBox w M).hi

private instance (v w a b : ℚ) : Decidable (pathGapCheck v w a b) := by
  unfold pathGapCheck
  infer_instance

private theorem path_gap_sound {v w a b : ℚ} (hv : 0 < v) (hw : 0 < w)
    (h : pathGapCheck v w a b) {t : ℝ} (ht : t ∈ Icc (a:ℝ) (b:ℝ)) :
    profile t w < profile t v := by
  let m := (a+b)/2
  let M := qBox m m
  let Q := qBox a b
  let Zv := widthBox v v (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  let Zw := widthBox w w (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  let D := sub (pathSlopeBox v a b Zv) (pathSlopeBox w a b Zw)
  obtain ⟨ha,hb,hmv,hmw,hqv,hqw,hgap⟩ := h
  have hm : (m:ℝ) ∈ Icc (a:ℝ) (b:ℝ) := by
    unfold m
    push_cast
    constructor <;> linarith only [ht.1,ht.2]
  have hOn (x : ℝ) (hx : x ∈ Icc (a:ℝ) (b:ℝ)) : x ∈ Icc (0:ℝ) 1 :=
    ⟨(show 0 ≤ (a:ℝ) by exact_mod_cast ha).trans hx.1,hx.2.trans (by exact_mod_cast hb)⟩
  have hzv : Contains Zv (width m v) :=
    width_box_contains hv ⟨le_rfl,le_rfl⟩ (q_box_contains ha hb hm) hqv
  have hzw : Contains Zw (width t w) :=
    width_box_contains hw ⟨le_rfl,le_rfl⟩ (q_box_contains ha hb ht) hqw
  have hvp : (0:ℝ) < v := by exact_mod_cast hv
  have hwp : (0:ℝ) < w := by exact_mod_cast hw
  let zv := width m v
  let zw := width t w
  have hzvp : 0 < zv := (width_spec m hvp).1
  have hzwp : 0 < zw := (width_spec t hwp).1
  let G (x : ℝ) := rawHeight x v zv - rawHeight x w zw
  have hD (x : ℝ) : HasDerivAt G (pathScore x v zv-pathScore x w zw) x :=
    (path_partial x v hzvp).sub (path_partial x w hzwp)
  have hbnd (x : ℝ) (hx : x ∈ Icc (a:ℝ) (b:ℝ)) : |deriv G x| ≤ (maxAbs D:ℝ) := by
    rw [(hD x).deriv]
    exact abs_from_bounds
      (sub_contains (path_slope_contains ha hb hx hzv hqv.1)
        (path_slope_contains ha hb hx hzw hqw.1))
  have hd := Convex.norm_image_sub_le_of_norm_deriv_le (fun x _ ↦ (hD x).differentiableAt)
    (fun x hx ↦ by simpa only [Real.norm_eq_abs] using hbnd x hx) (convex_Icc _ _) hm ht
  simp only [Real.norm_eq_abs] at hd
  have ha' : 0 ≤ (maxAbs D:ℝ) := (abs_nonneg _).trans (hbnd t ht)
  have hdiff : |t-(m:ℝ)| ≤ ((b:ℝ)-(a:ℝ))/2 := by
    unfold m
    push_cast
    exact abs_le.mpr ⟨by linarith only [ht.1],by linarith only [ht.2]⟩
  have hcmp := (neg_le_of_abs_le hd).trans' (neg_le_neg
    (mul_le_mul_of_nonneg_left hdiff ha'))
  have hml : (m:ℝ) ∈ Icc (0:ℝ) 1 := hOn _ hm
  have hm0 : 0 ≤ m := by exact_mod_cast hml.1
  have hm1 : m ≤ 1 := by exact_mod_cast hml.2
  have hbv := profile_box_contains hv (q_box_contains hm0 hm1 ⟨le_rfl,le_rfl⟩) hmv
  have hbw := profile_box_contains hw (q_box_contains hm0 hm1 ⟨le_rfl,le_rfl⟩) hmw
  unfold G at hcmp
  rw [raw_height_eq (hOn _ ht),raw_height_eq (hOn _ ht),raw_height_eq hml,raw_height_eq hml] at hcmp
  have hvb := value_at_width_le (t := t) hvp hzvp
  have hwb := value_at_width_le (t := (m:ℝ)) hwp hzwp
  have heV : relativeHeight m v zv = profile m v := rfl
  have heW : relativeHeight t w zw = profile t w := rfl
  rw [heV,heW] at hcmp
  have hg : (maxAbs D:ℝ)*(((b:ℝ)-(a:ℝ))/2) < (profileBox v M).lo - (profileBox w M).hi := by
    exact_mod_cast hgap
  linarith only [hcmp,hvb,hwb,hbv.1,hbw.2,hg]

private def shapeSlopeBox (a b : ℚ) (Q : Fin 6 → Bounds) (Z : Bounds) : Bounds :=
  sub ⟨(descendedGamma b).lo,(descendedGamma a).hi⟩ (scale (1/2) (logKernels Q Z))

private theorem shape_slope_contains {l r : ℚ} {Q : Fin 6 → Bounds} {Z : Bounds} {t v z : ℝ}
    (hl : 0 < l) (hv : v ∈ Icc (l:ℝ) (r:ℝ))
    (hQ : ∀ i, 0 < (Q i).lo ∧ Contains (Q i) (q t i))
    (hZ : Contains Z z) (hz : 0 < Z.lo) :
    Contains (shapeSlopeBox l r Q Z) (gammaIncrement v-average (fun i ↦ log (1+q t i/z))/2) := by
  have hl' : (0:ℝ) < l := by exact_mod_cast hl
  have hv' := hl'.trans_le hv.1
  have hr : 0 < r := by exact_mod_cast hv'.trans_le hv.2
  have hd : Contains ⟨(descendedGamma r).lo,(descendedGamma l).hi⟩ (gammaIncrement v) :=
    ⟨(descended_gamma_contains hr).1.trans (gamma_antitone hv' hv.2),
      (gamma_antitone hl' hv.1).trans (descended_gamma_contains hl).2⟩
  have h := sub_contains hd (scale_contains (1/2) (log_kernels_contains hQ hz hZ))
  change Contains (shapeSlopeBox l r Q Z) _ at h
  have he : ((↑(1/2:ℚ)):ℝ)*average (fun i ↦ log (1+q t i/z)) =
      average (fun i ↦ log (1+q t i/z))/2 := by push_cast; ring
  rwa [he] at h

private def shapeGapCheck (t w l r : ℚ) : Prop :=
  let m := (l+r)/2
  let Q := qBox t t
  let Z := widthBox l r (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  0 < l ∧ checkPoint w Q ∧ checkPoint m Q ∧
    widthBoxCheck l r (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi) ∧
    maxAbs (shapeSlopeBox l r Q Z)*((r-l)/2) < (profileBox w Q).lo-(profileBox m Q).hi

private instance (t w l r : ℚ) : Decidable (shapeGapCheck t w l r) := by
  unfold shapeGapCheck
  infer_instance

private theorem shape_gap_sound {t w l r : ℚ} (ht : t ∈ Icc (0:ℚ) 1) (hw : 0 < w)
    (h : shapeGapCheck t w l r) {v : ℝ} (hv : v ∈ Icc (l:ℝ) (r:ℝ)) :
    profile t v < profile t w := by
  let m := (l+r)/2
  let Q := qBox t t
  let Z := widthBox l r (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  let D := shapeSlopeBox l r Q Z
  obtain ⟨hl,hcw,hcm,hcz,hgap⟩ := h
  have hQ := q_box_contains ht.1 ht.2 (t := (t:ℝ)) (by exact ⟨le_rfl,le_rfl⟩)
  have hZ := width_box_contains (t := (t:ℝ)) hl hv hQ hcz
  have hm : (m:ℝ) ∈ Icc (l:ℝ) (r:ℝ) := by
    unfold m
    push_cast
    constructor <;> linarith only [hv.1,hv.2]
  have hl' : (0:ℝ) < l := by exact_mod_cast hl
  have hm' : 0 < m := by exact_mod_cast hl'.trans_le hm.1
  let z := width t v
  have hz := (width_spec t (hl'.trans_le hv.1)).1
  have hD (x : ℝ) (hx : x ∈ Icc (l:ℝ) (r:ℝ)) :
      HasDerivAt (fun x ↦ relativeHeight t x z)
        (gammaIncrement x-average (fun i ↦ log (1+q t i/z))/2) x :=
    shape_partial t (hl'.trans_le hx.1) hz
  have hbound (x : ℝ) (hx : x ∈ Icc (l:ℝ) (r:ℝ)) :
      |deriv (fun x ↦ relativeHeight t x z) x| ≤ (maxAbs D:ℝ) := by
    rw [(hD x hx).deriv]
    exact abs_from_bounds (shape_slope_contains hl hx hQ hZ hcz.1)
  have hd := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun x hx ↦ (hD x hx).differentiableAt)
    (fun x hx ↦ by simpa only [Real.norm_eq_abs] using hbound x hx) (convex_Icc _ _) hm hv
  simp only [Real.norm_eq_abs] at hd
  have hspan : |v-(m:ℝ)| ≤ ((r:ℝ)-(l:ℝ))/2 := by
    unfold m
    push_cast
    exact abs_le.mpr ⟨by linarith only [hv.1],by linarith only [hv.2]⟩
  have hnonneg : 0 ≤ (maxAbs D:ℝ) := (abs_nonneg _).trans (hbound v hv)
  have hcomp := (le_of_abs_le hd).trans (mul_le_mul_of_nonneg_left hspan hnonneg)
  have hmwidth := value_at_width_le (t := (t:ℝ)) (v := (m:ℝ)) (by exact_mod_cast hm') hz
  have hmid := profile_box_contains hm' hQ hcm
  have hwit := profile_box_contains hw hQ hcw
  have he : relativeHeight t v z = profile t v := rfl
  rw [he] at hcomp
  have hg : (maxAbs D:ℝ)*(((r:ℝ)-(l:ℝ))/2) < (profileBox w Q).lo-(profileBox m Q).hi := by
    exact_mod_cast hgap
  linarith only [hcomp,hmwidth,hmid.2,hwit.1,hg]

private def shapeIncreasingCheck (a b l r : ℚ) : Prop :=
  let Q := qBox a b
  let Z := widthBox l r (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi)
  0 ≤ a ∧ b ≤ 1 ∧ 0 < l ∧ widthBoxCheck l r (fun i ↦ (Q i).lo) (fun i ↦ (Q i).hi) ∧
    0 ≤ (shapeSlopeBox l r Q Z).lo

private instance (a b l r : ℚ) : Decidable (shapeIncreasingCheck a b l r) := by
  unfold shapeIncreasingCheck
  infer_instance

private theorem shape_inc_sound {a b l r : ℚ} (h : shapeIncreasingCheck a b l r)
    {t : ℝ} (ht : t ∈ Icc (a:ℝ) (b:ℝ)) : MonotoneOn (profile t) (Icc (l:ℝ) (r:ℝ)) := by
  obtain ⟨ha,hb,hl,hC,hD⟩ := h
  apply shape_cell_mono (by exact_mod_cast hl)
  intro v hv x hx
  have hQ := q_box_contains ha hb ht
  have hz := width_box_contains (t := t) hl hx hQ hC
  exact (show (0:ℝ) ≤ _ by exact_mod_cast hD).trans (shape_slope_contains hl hv hQ hz hC.1).1

private def pathCover (v w : ℚ) : Bool :=
  cover (fun a b ↦ decide (pathGapCheck v w a b)) 0 1 14

set_option maxRecDepth 16000 in
set_option maxHeartbeats 6000000 in
-- Check the dyadic cover in exact rational arithmetic.
private theorem check_path_separator : pathCover 158 30 = true := by
  decide +kernel

set_option maxRecDepth 16000 in
set_option maxHeartbeats 6000000 in
-- Check the dyadic cover in exact rational arithmetic.
private theorem check_path_early : pathCover (11/2) 2 = true := by
  decide +kernel

private theorem checked_path_cover {v w : ℚ} (hv : 0 < v) (hw : 0 < w)
    (h : pathCover v w = true) {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) :
    profile t w < profile t v := by
  exact cover_sound (fun a b hc t ht' ↦ path_gap_sound hv hw (of_decide_eq_true hc) ht') h t
    (by simpa only [Rat.cast_zero,Rat.cast_one] using ht)


private def ShapeDominates (t w l r : ℚ) : Prop :=
  ∀ x ∈ Icc (l:ℝ) (r:ℝ), profile t x < profile t w

private theorem dominance_join {t w l a r : ℚ}
    (hL : ShapeDominates t w l a) (hR : ShapeDominates t w a r) : ShapeDominates t w l r := by
  intro x hx
  rcases le_or_gt x (a:ℝ) with h | h
  · exact hL x ⟨hx.1,h⟩
  · exact hR x ⟨h.le,hx.2⟩

private def ShapeMonotone (j : Fin 32) (l r : ℚ) : Prop :=
  ∀ t ∈ Icc (pointLo j:ℝ) (pointHi j:ℝ), MonotoneOn (profile t) (Icc (l:ℝ) (r:ℝ))

private theorem monotone_join {j : Fin 32} {l a r : ℚ}
    (hL : ShapeMonotone j l a) (hR : ShapeMonotone j a r) : ShapeMonotone j l r := by
  intro t ht x hx y hy hxy
  rcases le_or_gt y (a:ℝ) with h | h
  · exact hL t ht ⟨hx.1,hxy.trans h⟩ ⟨hy.1,h⟩ hxy
  rcases le_or_gt (a:ℝ) x with h' | h'
  · exact hR t ht ⟨h',hx.2⟩ ⟨h'.trans hxy,hy.2⟩ hxy
  · exact (hL t ht ⟨hx.1,h'.le⟩ ⟨hx.1.trans h'.le,le_rfl⟩ h'.le).trans
      (hR t ht ⟨le_rfl,h.le.trans hy.2⟩ ⟨h.le,hy.2⟩ h.le)

-- Every listed interval is checked separately by the kernel. The join
-- lemmas transport the checked bounds over adjacent closed intervals.

section
set_option maxRecDepth 8192
set_option maxHeartbeats 1200000

private theorem leftCell0 : ShapeDominates 0 (11/2) 30 (127829105/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := 30) (r := (127829105/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell1 : ShapeDominates 0 (11/2) (127829105/4194304) (64914545/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (127829105/4194304)) (r := (64914545/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell2 : ShapeDominates 0 (11/2) (64914545/2097152) (131829075/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (64914545/2097152)) (r := (131829075/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell3 : ShapeDominates 0 (11/2) (131829075/4194304) (33457265/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (131829075/4194304)) (r := (33457265/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell4 : ShapeDominates 0 (11/2) (33457265/1048576) (135829045/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (33457265/1048576)) (r := (135829045/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell5 : ShapeDominates 0 (11/2) (135829045/4194304) (68914515/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (135829045/4194304)) (r := (68914515/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell6 : ShapeDominates 0 (11/2) (68914515/2097152) (139829015/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (68914515/2097152)) (r := (139829015/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell7 : ShapeDominates 0 (11/2) (139829015/4194304) (17728625/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (139829015/4194304)) (r := (17728625/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell8 : ShapeDominates 0 (11/2) (17728625/524288) (143828985/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (17728625/524288)) (r := (143828985/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell9 : ShapeDominates 0 (11/2) (143828985/4194304) (72914485/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (143828985/4194304)) (r := (72914485/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell10 : ShapeDominates 0 (11/2) (72914485/2097152) (147828955/4194304) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (72914485/2097152)) (r := (147828955/4194304))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell11 : ShapeDominates 0 (11/2) (147828955/4194304) (37457235/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (147828955/4194304)) (r := (37457235/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell12 : ShapeDominates 0 (11/2) (37457235/1048576) (76914455/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (37457235/1048576)) (r := (76914455/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell13 : ShapeDominates 0 (11/2) (76914455/2097152) (9864305/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (76914455/2097152)) (r := (9864305/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell14 : ShapeDominates 0 (11/2) (9864305/262144) (80914425/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (9864305/262144)) (r := (80914425/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell15 : ShapeDominates 0 (11/2) (80914425/2097152) (41457205/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (80914425/2097152)) (r := (41457205/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell16 : ShapeDominates 0 (11/2) (41457205/1048576) (84914395/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (41457205/1048576)) (r := (84914395/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell17 : ShapeDominates 0 (11/2) (84914395/2097152) (21728595/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (84914395/2097152)) (r := (21728595/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell18 : ShapeDominates 0 (11/2) (21728595/524288) (88914365/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (21728595/524288)) (r := (88914365/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell19 : ShapeDominates 0 (11/2) (88914365/2097152) (45457175/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (88914365/2097152)) (r := (45457175/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell20 : ShapeDominates 0 (11/2) (45457175/1048576) (92914335/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (45457175/1048576)) (r := (92914335/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell21 : ShapeDominates 0 (11/2) (92914335/2097152) (5932145/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (92914335/2097152)) (r := (5932145/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell22 : ShapeDominates 0 (11/2) (5932145/131072) (96914305/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (5932145/131072)) (r := (96914305/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell23 : ShapeDominates 0 (11/2) (96914305/2097152) (49457145/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (96914305/2097152)) (r := (49457145/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell24 : ShapeDominates 0 (11/2) (49457145/1048576) (100914275/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (49457145/1048576)) (r := (100914275/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell25 : ShapeDominates 0 (11/2) (100914275/2097152) (25728565/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (100914275/2097152)) (r := (25728565/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell26 : ShapeDominates 0 (11/2) (25728565/524288) (104914245/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (25728565/524288)) (r := (104914245/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell27 : ShapeDominates 0 (11/2) (104914245/2097152) (53457115/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (104914245/2097152)) (r := (53457115/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell28 : ShapeDominates 0 (11/2) (53457115/1048576) (108914215/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (53457115/1048576)) (r := (108914215/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell29 : ShapeDominates 0 (11/2) (108914215/2097152) (13864275/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (108914215/2097152)) (r := (13864275/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell30 : ShapeDominates 0 (11/2) (13864275/262144) (112914185/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (13864275/262144)) (r := (112914185/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell31 : ShapeDominates 0 (11/2) (112914185/2097152) (57457085/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (112914185/2097152)) (r := (57457085/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell32 : ShapeDominates 0 (11/2) (57457085/1048576) (116914155/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (57457085/1048576)) (r := (116914155/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell33 : ShapeDominates 0 (11/2) (116914155/2097152) (29728535/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (116914155/2097152)) (r := (29728535/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell34 : ShapeDominates 0 (11/2) (29728535/524288) (120914125/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (29728535/524288)) (r := (120914125/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell35 : ShapeDominates 0 (11/2) (120914125/2097152) (61457055/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (120914125/2097152)) (r := (61457055/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell36 : ShapeDominates 0 (11/2) (61457055/1048576) (124914095/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (61457055/1048576)) (r := (124914095/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell37 : ShapeDominates 0 (11/2) (124914095/2097152) (3966065/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (124914095/2097152)) (r := (3966065/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell38 : ShapeDominates 0 (11/2) (3966065/65536) (128914065/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (3966065/65536)) (r := (128914065/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell39 : ShapeDominates 0 (11/2) (128914065/2097152) (65457025/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (128914065/2097152)) (r := (65457025/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell40 : ShapeDominates 0 (11/2) (65457025/1048576) (132914035/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (65457025/1048576)) (r := (132914035/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell41 : ShapeDominates 0 (11/2) (132914035/2097152) (33728505/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (132914035/2097152)) (r := (33728505/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell42 : ShapeDominates 0 (11/2) (33728505/524288) (136914005/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (33728505/524288)) (r := (136914005/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell43 : ShapeDominates 0 (11/2) (136914005/2097152) (69456995/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (136914005/2097152)) (r := (69456995/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell44 : ShapeDominates 0 (11/2) (69456995/1048576) (140913975/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (69456995/1048576)) (r := (140913975/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell45 : ShapeDominates 0 (11/2) (140913975/2097152) (17864245/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (140913975/2097152)) (r := (17864245/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell46 : ShapeDominates 0 (11/2) (17864245/262144) (144913945/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (17864245/262144)) (r := (144913945/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell47 : ShapeDominates 0 (11/2) (144913945/2097152) (73456965/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (144913945/2097152)) (r := (73456965/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell48 : ShapeDominates 0 (11/2) (73456965/1048576) (148913915/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (73456965/1048576)) (r := (148913915/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell49 : ShapeDominates 0 (11/2) (148913915/2097152) (37728475/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (148913915/2097152)) (r := (37728475/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell50 : ShapeDominates 0 (11/2) (37728475/524288) (152913885/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (37728475/524288)) (r := (152913885/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell51 : ShapeDominates 0 (11/2) (152913885/2097152) (77456935/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (152913885/2097152)) (r := (77456935/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell52 : ShapeDominates 0 (11/2) (77456935/1048576) (156913855/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (77456935/1048576)) (r := (156913855/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell53 : ShapeDominates 0 (11/2) (156913855/2097152) (9932115/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (156913855/2097152)) (r := (9932115/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell54 : ShapeDominates 0 (11/2) (9932115/131072) (160913825/2097152) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (9932115/131072)) (r := (160913825/2097152))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell55 : ShapeDominates 0 (11/2) (160913825/2097152) (81456905/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (160913825/2097152)) (r := (81456905/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell56 : ShapeDominates 0 (11/2) (81456905/1048576) (41728445/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (81456905/1048576)) (r := (41728445/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell57 : ShapeDominates 0 (11/2) (41728445/524288) (85456875/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (41728445/524288)) (r := (85456875/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell58 : ShapeDominates 0 (11/2) (85456875/1048576) (21864215/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (85456875/1048576)) (r := (21864215/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell59 : ShapeDominates 0 (11/2) (21864215/262144) (89456845/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (21864215/262144)) (r := (89456845/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell60 : ShapeDominates 0 (11/2) (89456845/1048576) (45728415/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (89456845/1048576)) (r := (45728415/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell61 : ShapeDominates 0 (11/2) (45728415/524288) (93456815/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (45728415/524288)) (r := (93456815/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell62 : ShapeDominates 0 (11/2) (93456815/1048576) (2983025/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (93456815/1048576)) (r := (2983025/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell63 : ShapeDominates 0 (11/2) (2983025/32768) (97456785/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2983025/32768)) (r := (97456785/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell64 : ShapeDominates 0 (11/2) (97456785/1048576) (49728385/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (97456785/1048576)) (r := (49728385/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell65 : ShapeDominates 0 (11/2) (49728385/524288) (101456755/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (49728385/524288)) (r := (101456755/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell66 : ShapeDominates 0 (11/2) (101456755/1048576) (25864185/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (101456755/1048576)) (r := (25864185/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell67 : ShapeDominates 0 (11/2) (25864185/262144) (105456725/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (25864185/262144)) (r := (105456725/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell68 : ShapeDominates 0 (11/2) (105456725/1048576) (53728355/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (105456725/1048576)) (r := (53728355/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell69 : ShapeDominates 0 (11/2) (53728355/524288) (109456695/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (53728355/524288)) (r := (109456695/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell70 : ShapeDominates 0 (11/2) (109456695/1048576) (13932085/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (109456695/1048576)) (r := (13932085/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell71 : ShapeDominates 0 (11/2) (13932085/131072) (113456665/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (13932085/131072)) (r := (113456665/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell72 : ShapeDominates 0 (11/2) (113456665/1048576) (57728325/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (113456665/1048576)) (r := (57728325/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell73 : ShapeDominates 0 (11/2) (57728325/524288) (117456635/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (57728325/524288)) (r := (117456635/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell74 : ShapeDominates 0 (11/2) (117456635/1048576) (29864155/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (117456635/1048576)) (r := (29864155/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell75 : ShapeDominates 0 (11/2) (29864155/262144) (121456605/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (29864155/262144)) (r := (121456605/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell76 : ShapeDominates 0 (11/2) (121456605/1048576) (61728295/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (121456605/1048576)) (r := (61728295/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell77 : ShapeDominates 0 (11/2) (61728295/524288) (125456575/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (61728295/524288)) (r := (125456575/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell78 : ShapeDominates 0 (11/2) (125456575/1048576) (7966035/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (125456575/1048576)) (r := (7966035/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell79 : ShapeDominates 0 (11/2) (7966035/65536) (129456545/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (7966035/65536)) (r := (129456545/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell80 : ShapeDominates 0 (11/2) (129456545/1048576) (65728265/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (129456545/1048576)) (r := (65728265/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell81 : ShapeDominates 0 (11/2) (65728265/524288) (133456515/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (65728265/524288)) (r := (133456515/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell82 : ShapeDominates 0 (11/2) (133456515/1048576) (33864125/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (133456515/1048576)) (r := (33864125/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell83 : ShapeDominates 0 (11/2) (33864125/262144) (137456485/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (33864125/262144)) (r := (137456485/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell84 : ShapeDominates 0 (11/2) (137456485/1048576) (69728235/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (137456485/1048576)) (r := (69728235/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell85 : ShapeDominates 0 (11/2) (69728235/524288) (141456455/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (69728235/524288)) (r := (141456455/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell86 : ShapeDominates 0 (11/2) (141456455/1048576) (17932055/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (141456455/1048576)) (r := (17932055/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell87 : ShapeDominates 0 (11/2) (17932055/131072) (145456425/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (17932055/131072)) (r := (145456425/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell88 : ShapeDominates 0 (11/2) (145456425/1048576) (73728205/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (145456425/1048576)) (r := (73728205/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell89 : ShapeDominates 0 (11/2) (73728205/524288) (149456395/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (73728205/524288)) (r := (149456395/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell90 : ShapeDominates 0 (11/2) (149456395/1048576) (37864095/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (149456395/1048576)) (r := (37864095/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell91 : ShapeDominates 0 (11/2) (37864095/262144) (153456365/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (37864095/262144)) (r := (153456365/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell92 : ShapeDominates 0 (11/2) (153456365/1048576) (77728175/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (153456365/1048576)) (r := (77728175/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell93 : ShapeDominates 0 (11/2) (77728175/524288) (157456335/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (77728175/524288)) (r := (157456335/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell94 : ShapeDominates 0 (11/2) (157456335/1048576) (2491505/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (157456335/1048576)) (r := (2491505/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell95 : ShapeDominates 0 (11/2) (2491505/16384) (161456305/1048576) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2491505/16384)) (r := (161456305/1048576))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell96 : ShapeDominates 0 (11/2) (161456305/1048576) (81728145/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (161456305/1048576)) (r := (81728145/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell97 : ShapeDominates 0 (11/2) (81728145/524288) (41864065/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (81728145/524288)) (r := (41864065/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell98 : ShapeDominates 0 (11/2) (41864065/262144) (85728115/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (41864065/262144)) (r := (85728115/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell99 : ShapeDominates 0 (11/2) (85728115/524288) (21932025/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (85728115/524288)) (r := (21932025/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell100 : ShapeDominates 0 (11/2) (21932025/131072) (89728085/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (21932025/131072)) (r := (89728085/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell101 : ShapeDominates 0 (11/2) (89728085/524288) (45864035/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (89728085/524288)) (r := (45864035/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell102 : ShapeDominates 0 (11/2) (45864035/262144) (93728055/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (45864035/262144)) (r := (93728055/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell103 : ShapeDominates 0 (11/2) (93728055/524288) (11966005/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (93728055/524288)) (r := (11966005/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell104 : ShapeDominates 0 (11/2) (11966005/65536) (97728025/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (11966005/65536)) (r := (97728025/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell105 : ShapeDominates 0 (11/2) (97728025/524288) (49864005/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (97728025/524288)) (r := (49864005/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell106 : ShapeDominates 0 (11/2) (49864005/262144) (101727995/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (49864005/262144)) (r := (101727995/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell107 : ShapeDominates 0 (11/2) (101727995/524288) (25931995/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (101727995/524288)) (r := (25931995/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell108 : ShapeDominates 0 (11/2) (25931995/131072) (105727965/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (25931995/131072)) (r := (105727965/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell109 : ShapeDominates 0 (11/2) (105727965/524288) (53863975/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (105727965/524288)) (r := (53863975/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell110 : ShapeDominates 0 (11/2) (53863975/262144) (109727935/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (53863975/262144)) (r := (109727935/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell111 : ShapeDominates 0 (11/2) (109727935/524288) (6982995/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (109727935/524288)) (r := (6982995/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell112 : ShapeDominates 0 (11/2) (6982995/32768) (113727905/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6982995/32768)) (r := (113727905/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell113 : ShapeDominates 0 (11/2) (113727905/524288) (57863945/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (113727905/524288)) (r := (57863945/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell114 : ShapeDominates 0 (11/2) (57863945/262144) (117727875/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (57863945/262144)) (r := (117727875/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell115 : ShapeDominates 0 (11/2) (117727875/524288) (29931965/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (117727875/524288)) (r := (29931965/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell116 : ShapeDominates 0 (11/2) (29931965/131072) (121727845/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (29931965/131072)) (r := (121727845/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell117 : ShapeDominates 0 (11/2) (121727845/524288) (61863915/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (121727845/524288)) (r := (61863915/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell118 : ShapeDominates 0 (11/2) (61863915/262144) (125727815/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (61863915/262144)) (r := (125727815/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell119 : ShapeDominates 0 (11/2) (125727815/524288) (15965975/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (125727815/524288)) (r := (15965975/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell120 : ShapeDominates 0 (11/2) (15965975/65536) (129727785/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (15965975/65536)) (r := (129727785/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell121 : ShapeDominates 0 (11/2) (129727785/524288) (65863885/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (129727785/524288)) (r := (65863885/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell122 : ShapeDominates 0 (11/2) (65863885/262144) (133727755/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (65863885/262144)) (r := (133727755/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell123 : ShapeDominates 0 (11/2) (133727755/524288) (33931935/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (133727755/524288)) (r := (33931935/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell124 : ShapeDominates 0 (11/2) (33931935/131072) (137727725/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (33931935/131072)) (r := (137727725/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell125 : ShapeDominates 0 (11/2) (137727725/524288) (69863855/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (137727725/524288)) (r := (69863855/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell126 : ShapeDominates 0 (11/2) (69863855/262144) (141727695/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (69863855/262144)) (r := (141727695/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell127 : ShapeDominates 0 (11/2) (141727695/524288) (2245745/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (141727695/524288)) (r := (2245745/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell128 : ShapeDominates 0 (11/2) (2245745/8192) (145727665/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2245745/8192)) (r := (145727665/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell129 : ShapeDominates 0 (11/2) (145727665/524288) (73863825/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (145727665/524288)) (r := (73863825/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell130 : ShapeDominates 0 (11/2) (73863825/262144) (149727635/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (73863825/262144)) (r := (149727635/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell131 : ShapeDominates 0 (11/2) (149727635/524288) (37931905/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (149727635/524288)) (r := (37931905/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell132 : ShapeDominates 0 (11/2) (37931905/131072) (153727605/524288) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (37931905/131072)) (r := (153727605/524288))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell133 : ShapeDominates 0 (11/2) (153727605/524288) (77863795/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (153727605/524288)) (r := (77863795/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell134 : ShapeDominates 0 (11/2) (77863795/262144) (19965945/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (77863795/262144)) (r := (19965945/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell135 : ShapeDominates 0 (11/2) (19965945/65536) (81863765/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (19965945/65536)) (r := (81863765/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell136 : ShapeDominates 0 (11/2) (81863765/262144) (41931875/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (81863765/262144)) (r := (41931875/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell137 : ShapeDominates 0 (11/2) (41931875/131072) (85863735/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (41931875/131072)) (r := (85863735/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell138 : ShapeDominates 0 (11/2) (85863735/262144) (10982965/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (85863735/262144)) (r := (10982965/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell139 : ShapeDominates 0 (11/2) (10982965/32768) (89863705/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10982965/32768)) (r := (89863705/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell140 : ShapeDominates 0 (11/2) (89863705/262144) (45931845/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (89863705/262144)) (r := (45931845/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell141 : ShapeDominates 0 (11/2) (45931845/131072) (93863675/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (45931845/131072)) (r := (93863675/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell142 : ShapeDominates 0 (11/2) (93863675/262144) (23965915/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (93863675/262144)) (r := (23965915/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell143 : ShapeDominates 0 (11/2) (23965915/65536) (97863645/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (23965915/65536)) (r := (97863645/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell144 : ShapeDominates 0 (11/2) (97863645/262144) (49931815/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (97863645/262144)) (r := (49931815/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell145 : ShapeDominates 0 (11/2) (49931815/131072) (101863615/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (49931815/131072)) (r := (101863615/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell146 : ShapeDominates 0 (11/2) (101863615/262144) (6491475/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (101863615/262144)) (r := (6491475/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell147 : ShapeDominates 0 (11/2) (6491475/16384) (105863585/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6491475/16384)) (r := (105863585/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell148 : ShapeDominates 0 (11/2) (105863585/262144) (53931785/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (105863585/262144)) (r := (53931785/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell149 : ShapeDominates 0 (11/2) (53931785/131072) (109863555/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (53931785/131072)) (r := (109863555/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell150 : ShapeDominates 0 (11/2) (109863555/262144) (27965885/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (109863555/262144)) (r := (27965885/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell151 : ShapeDominates 0 (11/2) (27965885/65536) (113863525/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (27965885/65536)) (r := (113863525/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell152 : ShapeDominates 0 (11/2) (113863525/262144) (57931755/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (113863525/262144)) (r := (57931755/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell153 : ShapeDominates 0 (11/2) (57931755/131072) (117863495/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (57931755/131072)) (r := (117863495/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell154 : ShapeDominates 0 (11/2) (117863495/262144) (14982935/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (117863495/262144)) (r := (14982935/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell155 : ShapeDominates 0 (11/2) (14982935/32768) (121863465/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14982935/32768)) (r := (121863465/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell156 : ShapeDominates 0 (11/2) (121863465/262144) (61931725/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (121863465/262144)) (r := (61931725/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell157 : ShapeDominates 0 (11/2) (61931725/131072) (125863435/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (61931725/131072)) (r := (125863435/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell158 : ShapeDominates 0 (11/2) (125863435/262144) (31965855/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (125863435/262144)) (r := (31965855/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell159 : ShapeDominates 0 (11/2) (31965855/65536) (129863405/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (31965855/65536)) (r := (129863405/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell160 : ShapeDominates 0 (11/2) (129863405/262144) (65931695/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (129863405/262144)) (r := (65931695/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell161 : ShapeDominates 0 (11/2) (65931695/131072) (133863375/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (65931695/131072)) (r := (133863375/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell162 : ShapeDominates 0 (11/2) (133863375/262144) (2122865/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (133863375/262144)) (r := (2122865/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell163 : ShapeDominates 0 (11/2) (2122865/4096) (137863345/262144) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2122865/4096)) (r := (137863345/262144))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell164 : ShapeDominates 0 (11/2) (137863345/262144) (69931665/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (137863345/262144)) (r := (69931665/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell165 : ShapeDominates 0 (11/2) (69931665/131072) (35965825/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (69931665/131072)) (r := (35965825/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell166 : ShapeDominates 0 (11/2) (35965825/65536) (73931635/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (35965825/65536)) (r := (73931635/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell167 : ShapeDominates 0 (11/2) (73931635/131072) (18982905/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (73931635/131072)) (r := (18982905/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell168 : ShapeDominates 0 (11/2) (18982905/32768) (77931605/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18982905/32768)) (r := (77931605/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell169 : ShapeDominates 0 (11/2) (77931605/131072) (39965795/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (77931605/131072)) (r := (39965795/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell170 : ShapeDominates 0 (11/2) (39965795/65536) (81931575/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (39965795/65536)) (r := (81931575/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell171 : ShapeDominates 0 (11/2) (81931575/131072) (10491445/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (81931575/131072)) (r := (10491445/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell172 : ShapeDominates 0 (11/2) (10491445/16384) (85931545/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10491445/16384)) (r := (85931545/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell173 : ShapeDominates 0 (11/2) (85931545/131072) (43965765/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (85931545/131072)) (r := (43965765/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell174 : ShapeDominates 0 (11/2) (43965765/65536) (89931515/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (43965765/65536)) (r := (89931515/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell175 : ShapeDominates 0 (11/2) (89931515/131072) (22982875/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (89931515/131072)) (r := (22982875/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell176 : ShapeDominates 0 (11/2) (22982875/32768) (93931485/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22982875/32768)) (r := (93931485/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell177 : ShapeDominates 0 (11/2) (93931485/131072) (47965735/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (93931485/131072)) (r := (47965735/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell178 : ShapeDominates 0 (11/2) (47965735/65536) (97931455/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (47965735/65536)) (r := (97931455/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell179 : ShapeDominates 0 (11/2) (97931455/131072) (6245715/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (97931455/131072)) (r := (6245715/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell180 : ShapeDominates 0 (11/2) (6245715/8192) (101931425/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6245715/8192)) (r := (101931425/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell181 : ShapeDominates 0 (11/2) (101931425/131072) (51965705/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (101931425/131072)) (r := (51965705/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell182 : ShapeDominates 0 (11/2) (51965705/65536) (105931395/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (51965705/65536)) (r := (105931395/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell183 : ShapeDominates 0 (11/2) (105931395/131072) (26982845/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (105931395/131072)) (r := (26982845/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell184 : ShapeDominates 0 (11/2) (26982845/32768) (109931365/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26982845/32768)) (r := (109931365/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell185 : ShapeDominates 0 (11/2) (109931365/131072) (55965675/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (109931365/131072)) (r := (55965675/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell186 : ShapeDominates 0 (11/2) (55965675/65536) (113931335/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (55965675/65536)) (r := (113931335/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell187 : ShapeDominates 0 (11/2) (113931335/131072) (14491415/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (113931335/131072)) (r := (14491415/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell188 : ShapeDominates 0 (11/2) (14491415/16384) (117931305/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14491415/16384)) (r := (117931305/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell189 : ShapeDominates 0 (11/2) (117931305/131072) (59965645/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (117931305/131072)) (r := (59965645/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell190 : ShapeDominates 0 (11/2) (59965645/65536) (121931275/131072) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (59965645/65536)) (r := (121931275/131072))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell191 : ShapeDominates 0 (11/2) (121931275/131072) (30982815/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (121931275/131072)) (r := (30982815/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell192 : ShapeDominates 0 (11/2) (30982815/32768) (63965615/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30982815/32768)) (r := (63965615/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell193 : ShapeDominates 0 (11/2) (63965615/65536) (2061425/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (63965615/65536)) (r := (2061425/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell194 : ShapeDominates 0 (11/2) (2061425/2048) (67965585/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2061425/2048)) (r := (67965585/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell195 : ShapeDominates 0 (11/2) (67965585/65536) (34982785/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (67965585/65536)) (r := (34982785/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell196 : ShapeDominates 0 (11/2) (34982785/32768) (71965555/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34982785/32768)) (r := (71965555/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell197 : ShapeDominates 0 (11/2) (71965555/65536) (18491385/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (71965555/65536)) (r := (18491385/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell198 : ShapeDominates 0 (11/2) (18491385/16384) (75965525/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18491385/16384)) (r := (75965525/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell199 : ShapeDominates 0 (11/2) (75965525/65536) (38982755/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (75965525/65536)) (r := (38982755/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell200 : ShapeDominates 0 (11/2) (38982755/32768) (79965495/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (38982755/32768)) (r := (79965495/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell201 : ShapeDominates 0 (11/2) (79965495/65536) (10245685/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (79965495/65536)) (r := (10245685/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell202 : ShapeDominates 0 (11/2) (10245685/8192) (83965465/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10245685/8192)) (r := (83965465/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell203 : ShapeDominates 0 (11/2) (83965465/65536) (42982725/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (83965465/65536)) (r := (42982725/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell204 : ShapeDominates 0 (11/2) (42982725/32768) (87965435/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (42982725/32768)) (r := (87965435/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell205 : ShapeDominates 0 (11/2) (87965435/65536) (22491355/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (87965435/65536)) (r := (22491355/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell206 : ShapeDominates 0 (11/2) (22491355/16384) (91965405/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22491355/16384)) (r := (91965405/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell207 : ShapeDominates 0 (11/2) (91965405/65536) (46982695/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (91965405/65536)) (r := (46982695/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell208 : ShapeDominates 0 (11/2) (46982695/32768) (95965375/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (46982695/32768)) (r := (95965375/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell209 : ShapeDominates 0 (11/2) (95965375/65536) (6122835/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (95965375/65536)) (r := (6122835/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell210 : ShapeDominates 0 (11/2) (6122835/4096) (99965345/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6122835/4096)) (r := (99965345/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell211 : ShapeDominates 0 (11/2) (99965345/65536) (50982665/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (99965345/65536)) (r := (50982665/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell212 : ShapeDominates 0 (11/2) (50982665/32768) (103965315/65536) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (50982665/32768)) (r := (103965315/65536))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell213 : ShapeDominates 0 (11/2) (103965315/65536) (26491325/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (103965315/65536)) (r := (26491325/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell214 : ShapeDominates 0 (11/2) (26491325/16384) (54982635/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26491325/16384)) (r := (54982635/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell215 : ShapeDominates 0 (11/2) (54982635/32768) (14245655/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (54982635/32768)) (r := (14245655/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell216 : ShapeDominates 0 (11/2) (14245655/8192) (58982605/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14245655/8192)) (r := (58982605/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell217 : ShapeDominates 0 (11/2) (58982605/32768) (30491295/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (58982605/32768)) (r := (30491295/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell218 : ShapeDominates 0 (11/2) (30491295/16384) (62982575/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30491295/16384)) (r := (62982575/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell219 : ShapeDominates 0 (11/2) (62982575/32768) (2030705/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (62982575/32768)) (r := (2030705/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell220 : ShapeDominates 0 (11/2) (2030705/1024) (66982545/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2030705/1024)) (r := (66982545/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell221 : ShapeDominates 0 (11/2) (66982545/32768) (34491265/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (66982545/32768)) (r := (34491265/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell222 : ShapeDominates 0 (11/2) (34491265/16384) (70982515/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34491265/16384)) (r := (70982515/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell223 : ShapeDominates 0 (11/2) (70982515/32768) (18245625/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (70982515/32768)) (r := (18245625/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell224 : ShapeDominates 0 (11/2) (18245625/8192) (74982485/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18245625/8192)) (r := (74982485/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell225 : ShapeDominates 0 (11/2) (74982485/32768) (38491235/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (74982485/32768)) (r := (38491235/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell226 : ShapeDominates 0 (11/2) (38491235/16384) (78982455/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (38491235/16384)) (r := (78982455/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell227 : ShapeDominates 0 (11/2) (78982455/32768) (10122805/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (78982455/32768)) (r := (10122805/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell228 : ShapeDominates 0 (11/2) (10122805/4096) (82982425/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10122805/4096)) (r := (82982425/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell229 : ShapeDominates 0 (11/2) (82982425/32768) (42491205/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (82982425/32768)) (r := (42491205/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell230 : ShapeDominates 0 (11/2) (42491205/16384) (86982395/32768) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (42491205/16384)) (r := (86982395/32768))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell231 : ShapeDominates 0 (11/2) (86982395/32768) (22245595/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (86982395/32768)) (r := (22245595/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell232 : ShapeDominates 0 (11/2) (22245595/8192) (46491175/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22245595/8192)) (r := (46491175/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell233 : ShapeDominates 0 (11/2) (46491175/16384) (6061395/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (46491175/16384)) (r := (6061395/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell234 : ShapeDominates 0 (11/2) (6061395/2048) (50491145/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6061395/2048)) (r := (50491145/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell235 : ShapeDominates 0 (11/2) (50491145/16384) (26245565/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (50491145/16384)) (r := (26245565/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell236 : ShapeDominates 0 (11/2) (26245565/8192) (54491115/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26245565/8192)) (r := (54491115/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell237 : ShapeDominates 0 (11/2) (54491115/16384) (14122775/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (54491115/16384)) (r := (14122775/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell238 : ShapeDominates 0 (11/2) (14122775/4096) (58491085/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14122775/4096)) (r := (58491085/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell239 : ShapeDominates 0 (11/2) (58491085/16384) (30245535/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (58491085/16384)) (r := (30245535/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell240 : ShapeDominates 0 (11/2) (30245535/8192) (62491055/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30245535/8192)) (r := (62491055/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell241 : ShapeDominates 0 (11/2) (62491055/16384) (2015345/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (62491055/16384)) (r := (2015345/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell242 : ShapeDominates 0 (11/2) (2015345/512) (66491025/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2015345/512)) (r := (66491025/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell243 : ShapeDominates 0 (11/2) (66491025/16384) (34245505/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (66491025/16384)) (r := (34245505/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell244 : ShapeDominates 0 (11/2) (34245505/8192) (70490995/16384) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34245505/8192)) (r := (70490995/16384))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell245 : ShapeDominates 0 (11/2) (70490995/16384) (18122745/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (70490995/16384)) (r := (18122745/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell246 : ShapeDominates 0 (11/2) (18122745/4096) (38245475/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18122745/4096)) (r := (38245475/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell247 : ShapeDominates 0 (11/2) (38245475/8192) (10061365/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (38245475/8192)) (r := (10061365/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell248 : ShapeDominates 0 (11/2) (10061365/2048) (42245445/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10061365/2048)) (r := (42245445/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell249 : ShapeDominates 0 (11/2) (42245445/8192) (22122715/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (42245445/8192)) (r := (22122715/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell250 : ShapeDominates 0 (11/2) (22122715/4096) (46245415/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22122715/4096)) (r := (46245415/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell251 : ShapeDominates 0 (11/2) (46245415/8192) (6030675/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (46245415/8192)) (r := (6030675/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell252 : ShapeDominates 0 (11/2) (6030675/1024) (50245385/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6030675/1024)) (r := (50245385/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell253 : ShapeDominates 0 (11/2) (50245385/8192) (26122685/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (50245385/8192)) (r := (26122685/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell254 : ShapeDominates 0 (11/2) (26122685/4096) (54245355/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26122685/4096)) (r := (54245355/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell255 : ShapeDominates 0 (11/2) (54245355/8192) (14061335/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (54245355/8192)) (r := (14061335/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell256 : ShapeDominates 0 (11/2) (14061335/2048) (58245325/8192) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14061335/2048)) (r := (58245325/8192))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell257 : ShapeDominates 0 (11/2) (58245325/8192) (30122655/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (58245325/8192)) (r := (30122655/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell258 : ShapeDominates 0 (11/2) (30122655/4096) (2007665/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30122655/4096)) (r := (2007665/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell259 : ShapeDominates 0 (11/2) (2007665/256) (34122625/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2007665/256)) (r := (34122625/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell260 : ShapeDominates 0 (11/2) (34122625/4096) (18061305/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34122625/4096)) (r := (18061305/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell261 : ShapeDominates 0 (11/2) (18061305/2048) (38122595/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18061305/2048)) (r := (38122595/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell262 : ShapeDominates 0 (11/2) (38122595/4096) (10030645/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (38122595/4096)) (r := (10030645/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell263 : ShapeDominates 0 (11/2) (10030645/1024) (42122565/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10030645/1024)) (r := (42122565/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell264 : ShapeDominates 0 (11/2) (42122565/4096) (22061275/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (42122565/4096)) (r := (22061275/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell265 : ShapeDominates 0 (11/2) (22061275/2048) (46122535/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22061275/2048)) (r := (46122535/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell266 : ShapeDominates 0 (11/2) (46122535/4096) (6015315/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (46122535/4096)) (r := (6015315/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell267 : ShapeDominates 0 (11/2) (6015315/512) (50122505/4096) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6015315/512)) (r := (50122505/4096))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell268 : ShapeDominates 0 (11/2) (50122505/4096) (26061245/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (50122505/4096)) (r := (26061245/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell269 : ShapeDominates 0 (11/2) (26061245/2048) (14030615/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26061245/2048)) (r := (14030615/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell270 : ShapeDominates 0 (11/2) (14030615/1024) (30061215/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14030615/1024)) (r := (30061215/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell271 : ShapeDominates 0 (11/2) (30061215/2048) (2003825/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30061215/2048)) (r := (2003825/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell272 : ShapeDominates 0 (11/2) (2003825/128) (34061185/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2003825/128)) (r := (34061185/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell273 : ShapeDominates 0 (11/2) (34061185/2048) (18030585/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34061185/2048)) (r := (18030585/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell274 : ShapeDominates 0 (11/2) (18030585/1024) (38061155/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18030585/1024)) (r := (38061155/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell275 : ShapeDominates 0 (11/2) (38061155/2048) (10015285/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (38061155/2048)) (r := (10015285/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell276 : ShapeDominates 0 (11/2) (10015285/512) (42061125/2048) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10015285/512)) (r := (42061125/2048))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell277 : ShapeDominates 0 (11/2) (42061125/2048) (22030555/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (42061125/2048)) (r := (22030555/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell278 : ShapeDominates 0 (11/2) (22030555/1024) (6007635/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22030555/1024)) (r := (6007635/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell279 : ShapeDominates 0 (11/2) (6007635/256) (26030525/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6007635/256)) (r := (26030525/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell280 : ShapeDominates 0 (11/2) (26030525/1024) (14015255/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26030525/1024)) (r := (14015255/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell281 : ShapeDominates 0 (11/2) (14015255/512) (30030495/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14015255/512)) (r := (30030495/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell282 : ShapeDominates 0 (11/2) (30030495/1024) (2001905/64) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30030495/1024)) (r := (2001905/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell283 : ShapeDominates 0 (11/2) (2001905/64) (34030465/1024) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2001905/64)) (r := (34030465/1024))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell284 : ShapeDominates 0 (11/2) (34030465/1024) (18015225/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (34030465/1024)) (r := (18015225/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell285 : ShapeDominates 0 (11/2) (18015225/512) (10007605/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18015225/512)) (r := (10007605/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell286 : ShapeDominates 0 (11/2) (10007605/256) (22015195/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10007605/256)) (r := (22015195/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell287 : ShapeDominates 0 (11/2) (22015195/512) (6003795/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22015195/512)) (r := (6003795/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell288 : ShapeDominates 0 (11/2) (6003795/128) (26015165/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6003795/128)) (r := (26015165/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell289 : ShapeDominates 0 (11/2) (26015165/512) (14007575/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26015165/512)) (r := (14007575/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell290 : ShapeDominates 0 (11/2) (14007575/256) (30015135/512) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14007575/256)) (r := (30015135/512))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell291 : ShapeDominates 0 (11/2) (30015135/512) (2000945/32) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (30015135/512)) (r := (2000945/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell292 : ShapeDominates 0 (11/2) (2000945/32) (18007545/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2000945/32)) (r := (18007545/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell293 : ShapeDominates 0 (11/2) (18007545/256) (10003765/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18007545/256)) (r := (10003765/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell294 : ShapeDominates 0 (11/2) (10003765/128) (22007515/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10003765/128)) (r := (22007515/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell295 : ShapeDominates 0 (11/2) (22007515/256) (6001875/64) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22007515/256)) (r := (6001875/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell296 : ShapeDominates 0 (11/2) (6001875/64) (26007485/256) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6001875/64)) (r := (26007485/256))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell297 : ShapeDominates 0 (11/2) (26007485/256) (14003735/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (26007485/256)) (r := (14003735/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell298 : ShapeDominates 0 (11/2) (14003735/128) (2000465/16) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14003735/128)) (r := (2000465/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell299 : ShapeDominates 0 (11/2) (2000465/16) (18003705/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2000465/16)) (r := (18003705/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell300 : ShapeDominates 0 (11/2) (18003705/128) (10001845/64) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18003705/128)) (r := (10001845/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell301 : ShapeDominates 0 (11/2) (10001845/64) (22003675/128) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10001845/64)) (r := (22003675/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell302 : ShapeDominates 0 (11/2) (22003675/128) (6000915/32) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (22003675/128)) (r := (6000915/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell303 : ShapeDominates 0 (11/2) (6000915/32) (14001815/64) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6000915/32)) (r := (14001815/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell304 : ShapeDominates 0 (11/2) (14001815/64) (2000225/8) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14001815/64)) (r := (2000225/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell305 : ShapeDominates 0 (11/2) (2000225/8) (18001785/64) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2000225/8)) (r := (18001785/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell306 : ShapeDominates 0 (11/2) (18001785/64) (10000885/32) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18001785/64)) (r := (10000885/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell307 : ShapeDominates 0 (11/2) (10000885/32) (6000435/16) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10000885/32)) (r := (6000435/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell308 : ShapeDominates 0 (11/2) (6000435/16) (14000855/32) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6000435/16)) (r := (14000855/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell309 : ShapeDominates 0 (11/2) (14000855/32) (2000105/4) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14000855/32)) (r := (2000105/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell310 : ShapeDominates 0 (11/2) (2000105/4) (18000825/32) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2000105/4)) (r := (18000825/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell311 : ShapeDominates 0 (11/2) (18000825/32) (10000405/16) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (18000825/32)) (r := (10000405/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell312 : ShapeDominates 0 (11/2) (10000405/16) (6000195/8) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10000405/16)) (r := (6000195/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell313 : ShapeDominates 0 (11/2) (6000195/8) (14000375/16) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6000195/8)) (r := (14000375/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell314 : ShapeDominates 0 (11/2) (14000375/16) (2000045/2) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14000375/16)) (r := (2000045/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell315 : ShapeDominates 0 (11/2) (2000045/2) (10000165/8) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (2000045/2)) (r := (10000165/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell316 : ShapeDominates 0 (11/2) (10000165/8) (6000075/4) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10000165/8)) (r := (6000075/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell317 : ShapeDominates 0 (11/2) (6000075/4) (14000135/8) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6000075/4)) (r := (14000135/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell318 : ShapeDominates 0 (11/2) (14000135/8) 2000015 := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14000135/8)) (r := 2000015)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell319 : ShapeDominates 0 (11/2) 2000015 (10000045/4) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := 2000015) (r := (10000045/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell320 : ShapeDominates 0 (11/2) (10000045/4) (6000015/2) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (10000045/4)) (r := (6000015/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell321 : ShapeDominates 0 (11/2) (6000015/2) (14000015/4) := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (6000015/2)) (r := (14000015/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftCell322 : ShapeDominates 0 (11/2) (14000015/4) 4000000 := by
  intro x hx
  exact shape_gap_sound (t := 0) (w := (11/2)) (l := (14000015/4)) (r := 4000000)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem leftEndpointCover : ShapeDominates 0 (11/2) 30 4000000 :=
  (dominance_join
    (dominance_join
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell0 leftCell1)
                (dominance_join leftCell2 (dominance_join leftCell3 leftCell4)))
              (dominance_join
                (dominance_join leftCell5 leftCell6)
                (dominance_join leftCell7 (dominance_join leftCell8 leftCell9))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell10 leftCell11)
                (dominance_join leftCell12 (dominance_join leftCell13 leftCell14)))
              (dominance_join
                (dominance_join leftCell15 leftCell16)
                (dominance_join leftCell17 (dominance_join leftCell18 leftCell19)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell20 leftCell21)
                (dominance_join leftCell22 (dominance_join leftCell23 leftCell24)))
              (dominance_join
                (dominance_join leftCell25 leftCell26)
                (dominance_join leftCell27 (dominance_join leftCell28 leftCell29))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell30 leftCell31)
                (dominance_join leftCell32 (dominance_join leftCell33 leftCell34)))
              (dominance_join
                (dominance_join leftCell35 leftCell36)
                (dominance_join leftCell37 (dominance_join leftCell38 leftCell39))))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell40 leftCell41)
                (dominance_join leftCell42 (dominance_join leftCell43 leftCell44)))
              (dominance_join
                (dominance_join leftCell45 leftCell46)
                (dominance_join leftCell47 (dominance_join leftCell48 leftCell49))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell50 leftCell51)
                (dominance_join leftCell52 (dominance_join leftCell53 leftCell54)))
              (dominance_join
                (dominance_join leftCell55 leftCell56)
                (dominance_join leftCell57 (dominance_join leftCell58 leftCell59)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell60 leftCell61)
                (dominance_join leftCell62 (dominance_join leftCell63 leftCell64)))
              (dominance_join
                (dominance_join leftCell65 leftCell66)
                (dominance_join leftCell67 (dominance_join leftCell68 leftCell69))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell70 leftCell71)
                (dominance_join leftCell72 (dominance_join leftCell73 leftCell74)))
              (dominance_join
                (dominance_join leftCell75 leftCell76)
                (dominance_join leftCell77 (dominance_join leftCell78 leftCell79)))))))
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell80 leftCell81)
                (dominance_join leftCell82 (dominance_join leftCell83 leftCell84)))
              (dominance_join
                (dominance_join leftCell85 leftCell86)
                (dominance_join leftCell87 (dominance_join leftCell88 leftCell89))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell90 leftCell91)
                (dominance_join leftCell92 (dominance_join leftCell93 leftCell94)))
              (dominance_join
                (dominance_join leftCell95 leftCell96)
                (dominance_join leftCell97 (dominance_join leftCell98 leftCell99)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell100 leftCell101)
                (dominance_join leftCell102 (dominance_join leftCell103 leftCell104)))
              (dominance_join
                (dominance_join leftCell105 leftCell106)
                (dominance_join leftCell107 (dominance_join leftCell108 leftCell109))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell110 leftCell111)
                (dominance_join leftCell112 (dominance_join leftCell113 leftCell114)))
              (dominance_join
                (dominance_join leftCell115 leftCell116)
                (dominance_join leftCell117 (dominance_join leftCell118 leftCell119))))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell120 leftCell121)
                (dominance_join leftCell122 (dominance_join leftCell123 leftCell124)))
              (dominance_join
                (dominance_join leftCell125 leftCell126)
                (dominance_join leftCell127 (dominance_join leftCell128 leftCell129))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell130 leftCell131)
                (dominance_join leftCell132 (dominance_join leftCell133 leftCell134)))
              (dominance_join
                (dominance_join leftCell135 leftCell136)
                (dominance_join leftCell137 (dominance_join leftCell138 leftCell139)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell140 leftCell141)
                (dominance_join leftCell142 (dominance_join leftCell143 leftCell144)))
              (dominance_join
                (dominance_join leftCell145 leftCell146)
                (dominance_join leftCell147 (dominance_join leftCell148 leftCell149))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell150 leftCell151)
                (dominance_join leftCell152 (dominance_join leftCell153 leftCell154)))
              (dominance_join
                (dominance_join leftCell155 (dominance_join leftCell156 leftCell157))
                (dominance_join leftCell158 (dominance_join leftCell159 leftCell160))))))))
    (dominance_join
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell161 leftCell162)
                (dominance_join leftCell163 (dominance_join leftCell164 leftCell165)))
              (dominance_join
                (dominance_join leftCell166 leftCell167)
                (dominance_join leftCell168 (dominance_join leftCell169 leftCell170))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell171 leftCell172)
                (dominance_join leftCell173 (dominance_join leftCell174 leftCell175)))
              (dominance_join
                (dominance_join leftCell176 leftCell177)
                (dominance_join leftCell178 (dominance_join leftCell179 leftCell180)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell181 leftCell182)
                (dominance_join leftCell183 (dominance_join leftCell184 leftCell185)))
              (dominance_join
                (dominance_join leftCell186 leftCell187)
                (dominance_join leftCell188 (dominance_join leftCell189 leftCell190))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell191 leftCell192)
                (dominance_join leftCell193 (dominance_join leftCell194 leftCell195)))
              (dominance_join
                (dominance_join leftCell196 leftCell197)
                (dominance_join leftCell198 (dominance_join leftCell199 leftCell200))))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell201 leftCell202)
                (dominance_join leftCell203 (dominance_join leftCell204 leftCell205)))
              (dominance_join
                (dominance_join leftCell206 leftCell207)
                (dominance_join leftCell208 (dominance_join leftCell209 leftCell210))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell211 leftCell212)
                (dominance_join leftCell213 (dominance_join leftCell214 leftCell215)))
              (dominance_join
                (dominance_join leftCell216 leftCell217)
                (dominance_join leftCell218 (dominance_join leftCell219 leftCell220)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell221 leftCell222)
                (dominance_join leftCell223 (dominance_join leftCell224 leftCell225)))
              (dominance_join
                (dominance_join leftCell226 leftCell227)
                (dominance_join leftCell228 (dominance_join leftCell229 leftCell230))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell231 leftCell232)
                (dominance_join leftCell233 (dominance_join leftCell234 leftCell235)))
              (dominance_join
                (dominance_join leftCell236 (dominance_join leftCell237 leftCell238))
                (dominance_join leftCell239 (dominance_join leftCell240 leftCell241)))))))
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell242 leftCell243)
                (dominance_join leftCell244 (dominance_join leftCell245 leftCell246)))
              (dominance_join
                (dominance_join leftCell247 leftCell248)
                (dominance_join leftCell249 (dominance_join leftCell250 leftCell251))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell252 leftCell253)
                (dominance_join leftCell254 (dominance_join leftCell255 leftCell256)))
              (dominance_join
                (dominance_join leftCell257 leftCell258)
                (dominance_join leftCell259 (dominance_join leftCell260 leftCell261)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell262 leftCell263)
                (dominance_join leftCell264 (dominance_join leftCell265 leftCell266)))
              (dominance_join
                (dominance_join leftCell267 leftCell268)
                (dominance_join leftCell269 (dominance_join leftCell270 leftCell271))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell272 leftCell273)
                (dominance_join leftCell274 (dominance_join leftCell275 leftCell276)))
              (dominance_join
                (dominance_join leftCell277 leftCell278)
                (dominance_join leftCell279 (dominance_join leftCell280 leftCell281))))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell282 leftCell283)
                (dominance_join leftCell284 (dominance_join leftCell285 leftCell286)))
              (dominance_join
                (dominance_join leftCell287 leftCell288)
                (dominance_join leftCell289 (dominance_join leftCell290 leftCell291))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell292 leftCell293)
                (dominance_join leftCell294 (dominance_join leftCell295 leftCell296)))
              (dominance_join
                (dominance_join leftCell297 leftCell298)
                (dominance_join leftCell299 (dominance_join leftCell300 leftCell301)))))
          (dominance_join
            (dominance_join
              (dominance_join
                (dominance_join leftCell302 leftCell303)
                (dominance_join leftCell304 (dominance_join leftCell305 leftCell306)))
              (dominance_join
                (dominance_join leftCell307 leftCell308)
                (dominance_join leftCell309 (dominance_join leftCell310 leftCell311))))
            (dominance_join
              (dominance_join
                (dominance_join leftCell312 leftCell313)
                (dominance_join leftCell314 (dominance_join leftCell315 leftCell316)))
              (dominance_join
                (dominance_join leftCell317 (dominance_join leftCell318 leftCell319))
                (dominance_join leftCell320 (dominance_join leftCell321 leftCell322)))))))))

private theorem rightCell0 : ShapeDominates 1 158 2 (71/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := 2) (r := (71/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell1 : ShapeDominates 1 158 (71/32) (39/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (71/32)) (r := (39/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell2 : ShapeDominates 1 158 (39/16) (163/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (39/16)) (r := (163/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell3 : ShapeDominates 1 158 (163/64) (85/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (163/64)) (r := (85/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell4 : ShapeDominates 1 158 (85/32) (177/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (85/32)) (r := (177/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell5 : ShapeDominates 1 158 (177/64) (23/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (177/64)) (r := (23/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell6 : ShapeDominates 1 158 (23/8) (191/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (23/8)) (r := (191/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell7 : ShapeDominates 1 158 (191/64) (99/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (191/64)) (r := (99/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell8 : ShapeDominates 1 158 (99/32) (205/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (99/32)) (r := (205/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell9 : ShapeDominates 1 158 (205/64) (53/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (205/64)) (r := (53/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell10 : ShapeDominates 1 158 (53/16) (219/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (53/16)) (r := (219/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell11 : ShapeDominates 1 158 (219/64) (113/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (219/64)) (r := (113/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell12 : ShapeDominates 1 158 (113/32) (233/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (113/32)) (r := (233/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell13 : ShapeDominates 1 158 (233/64) (15/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (233/64)) (r := (15/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell14 : ShapeDominates 1 158 (15/4) (247/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (15/4)) (r := (247/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell15 : ShapeDominates 1 158 (247/64) (127/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (247/64)) (r := (127/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell16 : ShapeDominates 1 158 (127/32) (261/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (127/32)) (r := (261/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell17 : ShapeDominates 1 158 (261/64) (67/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (261/64)) (r := (67/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell18 : ShapeDominates 1 158 (67/16) (543/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (67/16)) (r := (543/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell19 : ShapeDominates 1 158 (543/128) (275/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (543/128)) (r := (275/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell20 : ShapeDominates 1 158 (275/64) (557/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (275/64)) (r := (557/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell21 : ShapeDominates 1 158 (557/128) (141/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (557/128)) (r := (141/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell22 : ShapeDominates 1 158 (141/32) (571/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (141/32)) (r := (571/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell23 : ShapeDominates 1 158 (571/128) (289/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (571/128)) (r := (289/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell24 : ShapeDominates 1 158 (289/64) (585/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (289/64)) (r := (585/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell25 : ShapeDominates 1 158 (585/128) (37/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (585/128)) (r := (37/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell26 : ShapeDominates 1 158 (37/8) (599/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (37/8)) (r := (599/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell27 : ShapeDominates 1 158 (599/128) (303/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (599/128)) (r := (303/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell28 : ShapeDominates 1 158 (303/64) (613/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (303/64)) (r := (613/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell29 : ShapeDominates 1 158 (613/128) (155/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (613/128)) (r := (155/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell30 : ShapeDominates 1 158 (155/32) (627/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (155/32)) (r := (627/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell31 : ShapeDominates 1 158 (627/128) (317/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (627/128)) (r := (317/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell32 : ShapeDominates 1 158 (317/64) (641/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (317/64)) (r := (641/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell33 : ShapeDominates 1 158 (641/128) (81/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (641/128)) (r := (81/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell34 : ShapeDominates 1 158 (81/16) (655/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (81/16)) (r := (655/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell35 : ShapeDominates 1 158 (655/128) (331/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (655/128)) (r := (331/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell36 : ShapeDominates 1 158 (331/64) (669/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (331/64)) (r := (669/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell37 : ShapeDominates 1 158 (669/128) (169/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (669/128)) (r := (169/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell38 : ShapeDominates 1 158 (169/32) (683/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (169/32)) (r := (683/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell39 : ShapeDominates 1 158 (683/128) (345/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (683/128)) (r := (345/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell40 : ShapeDominates 1 158 (345/64) (697/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (345/64)) (r := (697/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell41 : ShapeDominates 1 158 (697/128) (11/2) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (697/128)) (r := (11/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell42 : ShapeDominates 1 158 (11/2) (711/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (11/2)) (r := (711/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell43 : ShapeDominates 1 158 (711/128) (359/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (711/128)) (r := (359/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell44 : ShapeDominates 1 158 (359/64) (725/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (359/64)) (r := (725/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell45 : ShapeDominates 1 158 (725/128) (183/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (725/128)) (r := (183/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell46 : ShapeDominates 1 158 (183/32) (739/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (183/32)) (r := (739/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell47 : ShapeDominates 1 158 (739/128) (373/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (739/128)) (r := (373/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell48 : ShapeDominates 1 158 (373/64) (753/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (373/64)) (r := (753/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell49 : ShapeDominates 1 158 (753/128) (95/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (753/128)) (r := (95/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell50 : ShapeDominates 1 158 (95/16) (767/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (95/16)) (r := (767/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell51 : ShapeDominates 1 158 (767/128) (387/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (767/128)) (r := (387/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell52 : ShapeDominates 1 158 (387/64) (781/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (387/64)) (r := (781/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell53 : ShapeDominates 1 158 (781/128) (197/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (781/128)) (r := (197/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell54 : ShapeDominates 1 158 (197/32) (795/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (197/32)) (r := (795/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell55 : ShapeDominates 1 158 (795/128) (401/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (795/128)) (r := (401/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell56 : ShapeDominates 1 158 (401/64) (809/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (401/64)) (r := (809/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell57 : ShapeDominates 1 158 (809/128) (51/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (809/128)) (r := (51/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell58 : ShapeDominates 1 158 (51/8) (823/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (51/8)) (r := (823/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell59 : ShapeDominates 1 158 (823/128) (415/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (823/128)) (r := (415/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell60 : ShapeDominates 1 158 (415/64) (837/128) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (415/64)) (r := (837/128))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell61 : ShapeDominates 1 158 (837/128) (211/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (837/128)) (r := (211/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell62 : ShapeDominates 1 158 (211/32) (429/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (211/32)) (r := (429/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell63 : ShapeDominates 1 158 (429/64) (109/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (429/64)) (r := (109/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell64 : ShapeDominates 1 158 (109/16) (443/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (109/16)) (r := (443/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell65 : ShapeDominates 1 158 (443/64) (225/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (443/64)) (r := (225/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell66 : ShapeDominates 1 158 (225/32) (457/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (225/32)) (r := (457/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell67 : ShapeDominates 1 158 (457/64) (29/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (457/64)) (r := (29/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell68 : ShapeDominates 1 158 (29/4) (471/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (29/4)) (r := (471/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell69 : ShapeDominates 1 158 (471/64) (239/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (471/64)) (r := (239/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell70 : ShapeDominates 1 158 (239/32) (485/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (239/32)) (r := (485/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell71 : ShapeDominates 1 158 (485/64) (123/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (485/64)) (r := (123/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell72 : ShapeDominates 1 158 (123/16) (499/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (123/16)) (r := (499/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell73 : ShapeDominates 1 158 (499/64) (253/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (499/64)) (r := (253/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell74 : ShapeDominates 1 158 (253/32) (513/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (253/32)) (r := (513/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell75 : ShapeDominates 1 158 (513/64) (65/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (513/64)) (r := (65/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell76 : ShapeDominates 1 158 (65/8) (527/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (65/8)) (r := (527/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell77 : ShapeDominates 1 158 (527/64) (267/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (527/64)) (r := (267/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell78 : ShapeDominates 1 158 (267/32) (541/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (267/32)) (r := (541/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell79 : ShapeDominates 1 158 (541/64) (137/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (541/64)) (r := (137/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell80 : ShapeDominates 1 158 (137/16) (555/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (137/16)) (r := (555/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell81 : ShapeDominates 1 158 (555/64) (281/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (555/64)) (r := (281/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell82 : ShapeDominates 1 158 (281/32) (569/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (281/32)) (r := (569/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell83 : ShapeDominates 1 158 (569/64) 9 := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (569/64)) (r := 9)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell84 : ShapeDominates 1 158 9 (583/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := 9) (r := (583/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell85 : ShapeDominates 1 158 (583/64) (295/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (583/64)) (r := (295/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell86 : ShapeDominates 1 158 (295/32) (597/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (295/32)) (r := (597/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell87 : ShapeDominates 1 158 (597/64) (151/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (597/64)) (r := (151/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell88 : ShapeDominates 1 158 (151/16) (611/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (151/16)) (r := (611/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell89 : ShapeDominates 1 158 (611/64) (309/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (611/64)) (r := (309/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell90 : ShapeDominates 1 158 (309/32) (625/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (309/32)) (r := (625/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell91 : ShapeDominates 1 158 (625/64) (79/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (625/64)) (r := (79/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell92 : ShapeDominates 1 158 (79/8) (639/64) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (79/8)) (r := (639/64))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell93 : ShapeDominates 1 158 (639/64) (323/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (639/64)) (r := (323/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell94 : ShapeDominates 1 158 (323/32) (165/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (323/32)) (r := (165/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell95 : ShapeDominates 1 158 (165/16) (337/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (165/16)) (r := (337/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell96 : ShapeDominates 1 158 (337/32) (43/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (337/32)) (r := (43/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell97 : ShapeDominates 1 158 (43/4) (351/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (43/4)) (r := (351/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell98 : ShapeDominates 1 158 (351/32) (179/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (351/32)) (r := (179/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell99 : ShapeDominates 1 158 (179/16) (365/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (179/16)) (r := (365/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell100 : ShapeDominates 1 158 (365/32) (93/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (365/32)) (r := (93/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell101 : ShapeDominates 1 158 (93/8) (379/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (93/8)) (r := (379/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell102 : ShapeDominates 1 158 (379/32) (193/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (379/32)) (r := (193/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell103 : ShapeDominates 1 158 (193/16) (393/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (193/16)) (r := (393/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell104 : ShapeDominates 1 158 (393/32) (25/2) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (393/32)) (r := (25/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell105 : ShapeDominates 1 158 (25/2) (407/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (25/2)) (r := (407/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell106 : ShapeDominates 1 158 (407/32) (207/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (407/32)) (r := (207/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell107 : ShapeDominates 1 158 (207/16) (421/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (207/16)) (r := (421/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell108 : ShapeDominates 1 158 (421/32) (107/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (421/32)) (r := (107/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell109 : ShapeDominates 1 158 (107/8) (435/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (107/8)) (r := (435/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell110 : ShapeDominates 1 158 (435/32) (221/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (435/32)) (r := (221/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell111 : ShapeDominates 1 158 (221/16) (449/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (221/16)) (r := (449/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell112 : ShapeDominates 1 158 (449/32) (57/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (449/32)) (r := (57/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell113 : ShapeDominates 1 158 (57/4) (463/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (57/4)) (r := (463/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell114 : ShapeDominates 1 158 (463/32) (235/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (463/32)) (r := (235/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell115 : ShapeDominates 1 158 (235/16) (477/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (235/16)) (r := (477/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell116 : ShapeDominates 1 158 (477/32) (121/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (477/32)) (r := (121/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell117 : ShapeDominates 1 158 (121/8) (491/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (121/8)) (r := (491/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell118 : ShapeDominates 1 158 (491/32) (249/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (491/32)) (r := (249/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell119 : ShapeDominates 1 158 (249/16) (505/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (249/16)) (r := (505/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell120 : ShapeDominates 1 158 (505/32) 16 := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (505/32)) (r := 16)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell121 : ShapeDominates 1 158 16 (519/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := 16) (r := (519/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell122 : ShapeDominates 1 158 (519/32) (263/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (519/32)) (r := (263/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell123 : ShapeDominates 1 158 (263/16) (533/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (263/16)) (r := (533/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell124 : ShapeDominates 1 158 (533/32) (135/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (533/32)) (r := (135/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell125 : ShapeDominates 1 158 (135/8) (547/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (135/8)) (r := (547/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell126 : ShapeDominates 1 158 (547/32) (277/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (547/32)) (r := (277/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell127 : ShapeDominates 1 158 (277/16) (561/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (277/16)) (r := (561/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell128 : ShapeDominates 1 158 (561/32) (71/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (561/32)) (r := (71/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell129 : ShapeDominates 1 158 (71/4) (575/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (71/4)) (r := (575/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell130 : ShapeDominates 1 158 (575/32) (291/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (575/32)) (r := (291/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell131 : ShapeDominates 1 158 (291/16) (589/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (291/16)) (r := (589/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell132 : ShapeDominates 1 158 (589/32) (149/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (589/32)) (r := (149/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell133 : ShapeDominates 1 158 (149/8) (603/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (149/8)) (r := (603/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell134 : ShapeDominates 1 158 (603/32) (305/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (603/32)) (r := (305/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell135 : ShapeDominates 1 158 (305/16) (617/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (305/16)) (r := (617/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell136 : ShapeDominates 1 158 (617/32) (39/2) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (617/32)) (r := (39/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell137 : ShapeDominates 1 158 (39/2) (631/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (39/2)) (r := (631/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell138 : ShapeDominates 1 158 (631/32) (319/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (631/32)) (r := (319/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell139 : ShapeDominates 1 158 (319/16) (645/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (319/16)) (r := (645/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell140 : ShapeDominates 1 158 (645/32) (163/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (645/32)) (r := (163/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell141 : ShapeDominates 1 158 (163/8) (659/32) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (163/8)) (r := (659/32))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell142 : ShapeDominates 1 158 (659/32) (333/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (659/32)) (r := (333/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell143 : ShapeDominates 1 158 (333/16) (85/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (333/16)) (r := (85/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell144 : ShapeDominates 1 158 (85/4) (347/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (85/4)) (r := (347/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell145 : ShapeDominates 1 158 (347/16) (177/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (347/16)) (r := (177/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell146 : ShapeDominates 1 158 (177/8) (361/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (177/8)) (r := (361/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell147 : ShapeDominates 1 158 (361/16) 23 := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (361/16)) (r := 23)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell148 : ShapeDominates 1 158 23 (375/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := 23) (r := (375/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell149 : ShapeDominates 1 158 (375/16) (191/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (375/16)) (r := (191/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell150 : ShapeDominates 1 158 (191/8) (389/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (191/8)) (r := (389/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell151 : ShapeDominates 1 158 (389/16) (99/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (389/16)) (r := (99/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell152 : ShapeDominates 1 158 (99/4) (403/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (99/4)) (r := (403/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell153 : ShapeDominates 1 158 (403/16) (205/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (403/16)) (r := (205/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell154 : ShapeDominates 1 158 (205/8) (417/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (205/8)) (r := (417/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell155 : ShapeDominates 1 158 (417/16) (53/2) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (417/16)) (r := (53/2))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell156 : ShapeDominates 1 158 (53/2) (431/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (53/2)) (r := (431/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell157 : ShapeDominates 1 158 (431/16) (219/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (431/16)) (r := (219/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell158 : ShapeDominates 1 158 (219/8) (445/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (219/8)) (r := (445/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell159 : ShapeDominates 1 158 (445/16) (113/4) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (445/16)) (r := (113/4))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell160 : ShapeDominates 1 158 (113/4) (459/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (113/4)) (r := (459/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell161 : ShapeDominates 1 158 (459/16) (233/8) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (459/16)) (r := (233/8))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell162 : ShapeDominates 1 158 (233/8) (473/16) := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (233/8)) (r := (473/16))
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightCell163 : ShapeDominates 1 158 (473/16) 30 := by
  intro x hx
  exact shape_gap_sound (t := 1) (w := 158) (l := (473/16)) (r := 30)
    (by norm_num) (by norm_num) (by decide +kernel) hx

private theorem rightEndpointCover : ShapeDominates 1 158 2 30 :=
  (dominance_join
    (dominance_join
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell0 rightCell1)
              (dominance_join rightCell2 (dominance_join rightCell3 rightCell4)))
            (dominance_join
              (dominance_join rightCell5 rightCell6)
              (dominance_join rightCell7 (dominance_join rightCell8 rightCell9))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell10 rightCell11)
              (dominance_join rightCell12 (dominance_join rightCell13 rightCell14)))
            (dominance_join
              (dominance_join rightCell15 rightCell16)
              (dominance_join rightCell17 (dominance_join rightCell18 rightCell19)))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell20 rightCell21)
              (dominance_join rightCell22 (dominance_join rightCell23 rightCell24)))
            (dominance_join
              (dominance_join rightCell25 rightCell26)
              (dominance_join rightCell27 (dominance_join rightCell28 rightCell29))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell30 rightCell31)
              (dominance_join rightCell32 (dominance_join rightCell33 rightCell34)))
            (dominance_join
              (dominance_join rightCell35 (dominance_join rightCell36 rightCell37))
              (dominance_join rightCell38 (dominance_join rightCell39 rightCell40))))))
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell41 rightCell42)
              (dominance_join rightCell43 (dominance_join rightCell44 rightCell45)))
            (dominance_join
              (dominance_join rightCell46 rightCell47)
              (dominance_join rightCell48 (dominance_join rightCell49 rightCell50))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell51 rightCell52)
              (dominance_join rightCell53 (dominance_join rightCell54 rightCell55)))
            (dominance_join
              (dominance_join rightCell56 rightCell57)
              (dominance_join rightCell58 (dominance_join rightCell59 rightCell60)))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell61 rightCell62)
              (dominance_join rightCell63 (dominance_join rightCell64 rightCell65)))
            (dominance_join
              (dominance_join rightCell66 rightCell67)
              (dominance_join rightCell68 (dominance_join rightCell69 rightCell70))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell71 rightCell72)
              (dominance_join rightCell73 (dominance_join rightCell74 rightCell75)))
            (dominance_join
              (dominance_join rightCell76 (dominance_join rightCell77 rightCell78))
              (dominance_join rightCell79 (dominance_join rightCell80 rightCell81)))))))
    (dominance_join
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell82 rightCell83)
              (dominance_join rightCell84 (dominance_join rightCell85 rightCell86)))
            (dominance_join
              (dominance_join rightCell87 rightCell88)
              (dominance_join rightCell89 (dominance_join rightCell90 rightCell91))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell92 rightCell93)
              (dominance_join rightCell94 (dominance_join rightCell95 rightCell96)))
            (dominance_join
              (dominance_join rightCell97 rightCell98)
              (dominance_join rightCell99 (dominance_join rightCell100 rightCell101)))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell102 rightCell103)
              (dominance_join rightCell104 (dominance_join rightCell105 rightCell106)))
            (dominance_join
              (dominance_join rightCell107 rightCell108)
              (dominance_join rightCell109 (dominance_join rightCell110 rightCell111))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell112 rightCell113)
              (dominance_join rightCell114 (dominance_join rightCell115 rightCell116)))
            (dominance_join
              (dominance_join rightCell117 (dominance_join rightCell118 rightCell119))
              (dominance_join rightCell120 (dominance_join rightCell121 rightCell122))))))
      (dominance_join
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell123 rightCell124)
              (dominance_join rightCell125 (dominance_join rightCell126 rightCell127)))
            (dominance_join
              (dominance_join rightCell128 rightCell129)
              (dominance_join rightCell130 (dominance_join rightCell131 rightCell132))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell133 rightCell134)
              (dominance_join rightCell135 (dominance_join rightCell136 rightCell137)))
            (dominance_join
              (dominance_join rightCell138 rightCell139)
              (dominance_join rightCell140 (dominance_join rightCell141 rightCell142)))))
        (dominance_join
          (dominance_join
            (dominance_join
              (dominance_join rightCell143 rightCell144)
              (dominance_join rightCell145 (dominance_join rightCell146 rightCell147)))
            (dominance_join
              (dominance_join rightCell148 rightCell149)
              (dominance_join rightCell150 (dominance_join rightCell151 rightCell152))))
          (dominance_join
            (dominance_join
              (dominance_join rightCell153 rightCell154)
              (dominance_join rightCell155 (dominance_join rightCell156 rightCell157)))
            (dominance_join
              (dominance_join rightCell158 (dominance_join rightCell159 rightCell160))
              (dominance_join rightCell161 (dominance_join rightCell162 rightCell163))))))))

private theorem lowCell0_0 : ShapeMonotone 0 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell0_1 : ShapeMonotone 0 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell0_2 : ShapeMonotone 0 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell0_3 : ShapeMonotone 0 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell0_4 : ShapeMonotone 0 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell0_5 : ShapeMonotone 0 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell0_6 : ShapeMonotone 0 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell0_7 : ShapeMonotone 0 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell0_8 : ShapeMonotone 0 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell0_9 : ShapeMonotone 0 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell0_10 : ShapeMonotone 0 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell0_11 : ShapeMonotone 0 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell0_12 : ShapeMonotone 0 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell0_13 : ShapeMonotone 0 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell0_14 : ShapeMonotone 0 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell0_15 : ShapeMonotone 0 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 0) (b := pointHi 0) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover0 : ShapeMonotone 0 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell0_0 lowCell0_1) (monotone_join lowCell0_2 lowCell0_3))
      (monotone_join (monotone_join lowCell0_4 lowCell0_5) (monotone_join lowCell0_6 lowCell0_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell0_8 lowCell0_9) (monotone_join lowCell0_10 lowCell0_11))
      (monotone_join (monotone_join lowCell0_12 lowCell0_13) (monotone_join lowCell0_14 lowCell0_15))))

private theorem lowCell1_0 : ShapeMonotone 1 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell1_1 : ShapeMonotone 1 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell1_2 : ShapeMonotone 1 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell1_3 : ShapeMonotone 1 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell1_4 : ShapeMonotone 1 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell1_5 : ShapeMonotone 1 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell1_6 : ShapeMonotone 1 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell1_7 : ShapeMonotone 1 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell1_8 : ShapeMonotone 1 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell1_9 : ShapeMonotone 1 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell1_10 : ShapeMonotone 1 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell1_11 : ShapeMonotone 1 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell1_12 : ShapeMonotone 1 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell1_13 : ShapeMonotone 1 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell1_14 : ShapeMonotone 1 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell1_15 : ShapeMonotone 1 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 1) (b := pointHi 1) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover1 : ShapeMonotone 1 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell1_0 lowCell1_1) (monotone_join lowCell1_2 lowCell1_3))
      (monotone_join (monotone_join lowCell1_4 lowCell1_5) (monotone_join lowCell1_6 lowCell1_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell1_8 lowCell1_9) (monotone_join lowCell1_10 lowCell1_11))
      (monotone_join (monotone_join lowCell1_12 lowCell1_13) (monotone_join lowCell1_14 lowCell1_15))))

private theorem lowCell2_0 : ShapeMonotone 2 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell2_1 : ShapeMonotone 2 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell2_2 : ShapeMonotone 2 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell2_3 : ShapeMonotone 2 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell2_4 : ShapeMonotone 2 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell2_5 : ShapeMonotone 2 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell2_6 : ShapeMonotone 2 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell2_7 : ShapeMonotone 2 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell2_8 : ShapeMonotone 2 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell2_9 : ShapeMonotone 2 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell2_10 : ShapeMonotone 2 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell2_11 : ShapeMonotone 2 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell2_12 : ShapeMonotone 2 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell2_13 : ShapeMonotone 2 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell2_14 : ShapeMonotone 2 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell2_15 : ShapeMonotone 2 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 2) (b := pointHi 2) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover2 : ShapeMonotone 2 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell2_0 lowCell2_1) (monotone_join lowCell2_2 lowCell2_3))
      (monotone_join (monotone_join lowCell2_4 lowCell2_5) (monotone_join lowCell2_6 lowCell2_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell2_8 lowCell2_9) (monotone_join lowCell2_10 lowCell2_11))
      (monotone_join (monotone_join lowCell2_12 lowCell2_13) (monotone_join lowCell2_14 lowCell2_15))))

private theorem lowCell3_0 : ShapeMonotone 3 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell3_1 : ShapeMonotone 3 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell3_2 : ShapeMonotone 3 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell3_3 : ShapeMonotone 3 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell3_4 : ShapeMonotone 3 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell3_5 : ShapeMonotone 3 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell3_6 : ShapeMonotone 3 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell3_7 : ShapeMonotone 3 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell3_8 : ShapeMonotone 3 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell3_9 : ShapeMonotone 3 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell3_10 : ShapeMonotone 3 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell3_11 : ShapeMonotone 3 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell3_12 : ShapeMonotone 3 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell3_13 : ShapeMonotone 3 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell3_14 : ShapeMonotone 3 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell3_15 : ShapeMonotone 3 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 3) (b := pointHi 3) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover3 : ShapeMonotone 3 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell3_0 lowCell3_1) (monotone_join lowCell3_2 lowCell3_3))
      (monotone_join (monotone_join lowCell3_4 lowCell3_5) (monotone_join lowCell3_6 lowCell3_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell3_8 lowCell3_9) (monotone_join lowCell3_10 lowCell3_11))
      (monotone_join (monotone_join lowCell3_12 lowCell3_13) (monotone_join lowCell3_14 lowCell3_15))))

private theorem lowCell4_0 : ShapeMonotone 4 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell4_1 : ShapeMonotone 4 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell4_2 : ShapeMonotone 4 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell4_3 : ShapeMonotone 4 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell4_4 : ShapeMonotone 4 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell4_5 : ShapeMonotone 4 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell4_6 : ShapeMonotone 4 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell4_7 : ShapeMonotone 4 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell4_8 : ShapeMonotone 4 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell4_9 : ShapeMonotone 4 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell4_10 : ShapeMonotone 4 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell4_11 : ShapeMonotone 4 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell4_12 : ShapeMonotone 4 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell4_13 : ShapeMonotone 4 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell4_14 : ShapeMonotone 4 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell4_15 : ShapeMonotone 4 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 4) (b := pointHi 4) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover4 : ShapeMonotone 4 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell4_0 lowCell4_1) (monotone_join lowCell4_2 lowCell4_3))
      (monotone_join (monotone_join lowCell4_4 lowCell4_5) (monotone_join lowCell4_6 lowCell4_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell4_8 lowCell4_9) (monotone_join lowCell4_10 lowCell4_11))
      (monotone_join (monotone_join lowCell4_12 lowCell4_13) (monotone_join lowCell4_14 lowCell4_15))))

private theorem lowCell5_0 : ShapeMonotone 5 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell5_1 : ShapeMonotone 5 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell5_2 : ShapeMonotone 5 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell5_3 : ShapeMonotone 5 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell5_4 : ShapeMonotone 5 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell5_5 : ShapeMonotone 5 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell5_6 : ShapeMonotone 5 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell5_7 : ShapeMonotone 5 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell5_8 : ShapeMonotone 5 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell5_9 : ShapeMonotone 5 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell5_10 : ShapeMonotone 5 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell5_11 : ShapeMonotone 5 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell5_12 : ShapeMonotone 5 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell5_13 : ShapeMonotone 5 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell5_14 : ShapeMonotone 5 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell5_15 : ShapeMonotone 5 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 5) (b := pointHi 5) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover5 : ShapeMonotone 5 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell5_0 lowCell5_1) (monotone_join lowCell5_2 lowCell5_3))
      (monotone_join (monotone_join lowCell5_4 lowCell5_5) (monotone_join lowCell5_6 lowCell5_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell5_8 lowCell5_9) (monotone_join lowCell5_10 lowCell5_11))
      (monotone_join (monotone_join lowCell5_12 lowCell5_13) (monotone_join lowCell5_14 lowCell5_15))))

private theorem lowCell6_0 : ShapeMonotone 6 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell6_1 : ShapeMonotone 6 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell6_2 : ShapeMonotone 6 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell6_3 : ShapeMonotone 6 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell6_4 : ShapeMonotone 6 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell6_5 : ShapeMonotone 6 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell6_6 : ShapeMonotone 6 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell6_7 : ShapeMonotone 6 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell6_8 : ShapeMonotone 6 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell6_9 : ShapeMonotone 6 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell6_10 : ShapeMonotone 6 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell6_11 : ShapeMonotone 6 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell6_12 : ShapeMonotone 6 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell6_13 : ShapeMonotone 6 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell6_14 : ShapeMonotone 6 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell6_15 : ShapeMonotone 6 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 6) (b := pointHi 6) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover6 : ShapeMonotone 6 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell6_0 lowCell6_1) (monotone_join lowCell6_2 lowCell6_3))
      (monotone_join (monotone_join lowCell6_4 lowCell6_5) (monotone_join lowCell6_6 lowCell6_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell6_8 lowCell6_9) (monotone_join lowCell6_10 lowCell6_11))
      (monotone_join (monotone_join lowCell6_12 lowCell6_13) (monotone_join lowCell6_14 lowCell6_15))))

private theorem lowCell7_0 : ShapeMonotone 7 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell7_1 : ShapeMonotone 7 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell7_2 : ShapeMonotone 7 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell7_3 : ShapeMonotone 7 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell7_4 : ShapeMonotone 7 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell7_5 : ShapeMonotone 7 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell7_6 : ShapeMonotone 7 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell7_7 : ShapeMonotone 7 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell7_8 : ShapeMonotone 7 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell7_9 : ShapeMonotone 7 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell7_10 : ShapeMonotone 7 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell7_11 : ShapeMonotone 7 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell7_12 : ShapeMonotone 7 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell7_13 : ShapeMonotone 7 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell7_14 : ShapeMonotone 7 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell7_15 : ShapeMonotone 7 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 7) (b := pointHi 7) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover7 : ShapeMonotone 7 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell7_0 lowCell7_1) (monotone_join lowCell7_2 lowCell7_3))
      (monotone_join (monotone_join lowCell7_4 lowCell7_5) (monotone_join lowCell7_6 lowCell7_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell7_8 lowCell7_9) (monotone_join lowCell7_10 lowCell7_11))
      (monotone_join (monotone_join lowCell7_12 lowCell7_13) (monotone_join lowCell7_14 lowCell7_15))))

private theorem lowCell8_0 : ShapeMonotone 8 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell8_1 : ShapeMonotone 8 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell8_2 : ShapeMonotone 8 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell8_3 : ShapeMonotone 8 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell8_4 : ShapeMonotone 8 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell8_5 : ShapeMonotone 8 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell8_6 : ShapeMonotone 8 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell8_7 : ShapeMonotone 8 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell8_8 : ShapeMonotone 8 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell8_9 : ShapeMonotone 8 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell8_10 : ShapeMonotone 8 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell8_11 : ShapeMonotone 8 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell8_12 : ShapeMonotone 8 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell8_13 : ShapeMonotone 8 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell8_14 : ShapeMonotone 8 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell8_15 : ShapeMonotone 8 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 8) (b := pointHi 8) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover8 : ShapeMonotone 8 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell8_0 lowCell8_1) (monotone_join lowCell8_2 lowCell8_3))
      (monotone_join (monotone_join lowCell8_4 lowCell8_5) (monotone_join lowCell8_6 lowCell8_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell8_8 lowCell8_9) (monotone_join lowCell8_10 lowCell8_11))
      (monotone_join (monotone_join lowCell8_12 lowCell8_13) (monotone_join lowCell8_14 lowCell8_15))))

private theorem lowCell9_0 : ShapeMonotone 9 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell9_1 : ShapeMonotone 9 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell9_2 : ShapeMonotone 9 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell9_3 : ShapeMonotone 9 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell9_4 : ShapeMonotone 9 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell9_5 : ShapeMonotone 9 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell9_6 : ShapeMonotone 9 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell9_7 : ShapeMonotone 9 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell9_8 : ShapeMonotone 9 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell9_9 : ShapeMonotone 9 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell9_10 : ShapeMonotone 9 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell9_11 : ShapeMonotone 9 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell9_12 : ShapeMonotone 9 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell9_13 : ShapeMonotone 9 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell9_14 : ShapeMonotone 9 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell9_15 : ShapeMonotone 9 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 9) (b := pointHi 9) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover9 : ShapeMonotone 9 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell9_0 lowCell9_1) (monotone_join lowCell9_2 lowCell9_3))
      (monotone_join (monotone_join lowCell9_4 lowCell9_5) (monotone_join lowCell9_6 lowCell9_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell9_8 lowCell9_9) (monotone_join lowCell9_10 lowCell9_11))
      (monotone_join (monotone_join lowCell9_12 lowCell9_13) (monotone_join lowCell9_14 lowCell9_15))))

private theorem lowCell10_0 : ShapeMonotone 10 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell10_1 : ShapeMonotone 10 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell10_2 : ShapeMonotone 10 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell10_3 : ShapeMonotone 10 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell10_4 : ShapeMonotone 10 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell10_5 : ShapeMonotone 10 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell10_6 : ShapeMonotone 10 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell10_7 : ShapeMonotone 10 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell10_8 : ShapeMonotone 10 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell10_9 : ShapeMonotone 10 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell10_10 : ShapeMonotone 10 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell10_11 : ShapeMonotone 10 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell10_12 : ShapeMonotone 10 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell10_13 : ShapeMonotone 10 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell10_14 : ShapeMonotone 10 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell10_15 : ShapeMonotone 10 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 10) (b := pointHi 10) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover10 : ShapeMonotone 10 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell10_0 lowCell10_1) (monotone_join lowCell10_2 lowCell10_3))
      (monotone_join (monotone_join lowCell10_4 lowCell10_5) (monotone_join lowCell10_6 lowCell10_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell10_8 lowCell10_9) (monotone_join lowCell10_10 lowCell10_11))
      (monotone_join (monotone_join lowCell10_12 lowCell10_13) (monotone_join lowCell10_14 lowCell10_15))))

private theorem lowCell11_0 : ShapeMonotone 11 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell11_1 : ShapeMonotone 11 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell11_2 : ShapeMonotone 11 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell11_3 : ShapeMonotone 11 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell11_4 : ShapeMonotone 11 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell11_5 : ShapeMonotone 11 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell11_6 : ShapeMonotone 11 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell11_7 : ShapeMonotone 11 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell11_8 : ShapeMonotone 11 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell11_9 : ShapeMonotone 11 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell11_10 : ShapeMonotone 11 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell11_11 : ShapeMonotone 11 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell11_12 : ShapeMonotone 11 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell11_13 : ShapeMonotone 11 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell11_14 : ShapeMonotone 11 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell11_15 : ShapeMonotone 11 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 11) (b := pointHi 11) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover11 : ShapeMonotone 11 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell11_0 lowCell11_1) (monotone_join lowCell11_2 lowCell11_3))
      (monotone_join (monotone_join lowCell11_4 lowCell11_5) (monotone_join lowCell11_6 lowCell11_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell11_8 lowCell11_9) (monotone_join lowCell11_10 lowCell11_11))
      (monotone_join (monotone_join lowCell11_12 lowCell11_13) (monotone_join lowCell11_14 lowCell11_15))))

private theorem lowCell12_0 : ShapeMonotone 12 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell12_1 : ShapeMonotone 12 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell12_2 : ShapeMonotone 12 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell12_3 : ShapeMonotone 12 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell12_4 : ShapeMonotone 12 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell12_5 : ShapeMonotone 12 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell12_6 : ShapeMonotone 12 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell12_7 : ShapeMonotone 12 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell12_8 : ShapeMonotone 12 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell12_9 : ShapeMonotone 12 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell12_10 : ShapeMonotone 12 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell12_11 : ShapeMonotone 12 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell12_12 : ShapeMonotone 12 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell12_13 : ShapeMonotone 12 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell12_14 : ShapeMonotone 12 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell12_15 : ShapeMonotone 12 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 12) (b := pointHi 12) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover12 : ShapeMonotone 12 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell12_0 lowCell12_1) (monotone_join lowCell12_2 lowCell12_3))
      (monotone_join (monotone_join lowCell12_4 lowCell12_5) (monotone_join lowCell12_6 lowCell12_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell12_8 lowCell12_9) (monotone_join lowCell12_10 lowCell12_11))
      (monotone_join (monotone_join lowCell12_12 lowCell12_13) (monotone_join lowCell12_14 lowCell12_15))))

private theorem lowCell13_0 : ShapeMonotone 13 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell13_1 : ShapeMonotone 13 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell13_2 : ShapeMonotone 13 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell13_3 : ShapeMonotone 13 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell13_4 : ShapeMonotone 13 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell13_5 : ShapeMonotone 13 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell13_6 : ShapeMonotone 13 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell13_7 : ShapeMonotone 13 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell13_8 : ShapeMonotone 13 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell13_9 : ShapeMonotone 13 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell13_10 : ShapeMonotone 13 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell13_11 : ShapeMonotone 13 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell13_12 : ShapeMonotone 13 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell13_13 : ShapeMonotone 13 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell13_14 : ShapeMonotone 13 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell13_15 : ShapeMonotone 13 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 13) (b := pointHi 13) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover13 : ShapeMonotone 13 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell13_0 lowCell13_1) (monotone_join lowCell13_2 lowCell13_3))
      (monotone_join (monotone_join lowCell13_4 lowCell13_5) (monotone_join lowCell13_6 lowCell13_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell13_8 lowCell13_9) (monotone_join lowCell13_10 lowCell13_11))
      (monotone_join (monotone_join lowCell13_12 lowCell13_13) (monotone_join lowCell13_14 lowCell13_15))))

private theorem lowCell14_0 : ShapeMonotone 14 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell14_1 : ShapeMonotone 14 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell14_2 : ShapeMonotone 14 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell14_3 : ShapeMonotone 14 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell14_4 : ShapeMonotone 14 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell14_5 : ShapeMonotone 14 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell14_6 : ShapeMonotone 14 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell14_7 : ShapeMonotone 14 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell14_8 : ShapeMonotone 14 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell14_9 : ShapeMonotone 14 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell14_10 : ShapeMonotone 14 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell14_11 : ShapeMonotone 14 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell14_12 : ShapeMonotone 14 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell14_13 : ShapeMonotone 14 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell14_14 : ShapeMonotone 14 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell14_15 : ShapeMonotone 14 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 14) (b := pointHi 14) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover14 : ShapeMonotone 14 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell14_0 lowCell14_1) (monotone_join lowCell14_2 lowCell14_3))
      (monotone_join (monotone_join lowCell14_4 lowCell14_5) (monotone_join lowCell14_6 lowCell14_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell14_8 lowCell14_9) (monotone_join lowCell14_10 lowCell14_11))
      (monotone_join (monotone_join lowCell14_12 lowCell14_13) (monotone_join lowCell14_14 lowCell14_15))))

private theorem lowCell15_0 : ShapeMonotone 15 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell15_1 : ShapeMonotone 15 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell15_2 : ShapeMonotone 15 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell15_3 : ShapeMonotone 15 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell15_4 : ShapeMonotone 15 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell15_5 : ShapeMonotone 15 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell15_6 : ShapeMonotone 15 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell15_7 : ShapeMonotone 15 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell15_8 : ShapeMonotone 15 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell15_9 : ShapeMonotone 15 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell15_10 : ShapeMonotone 15 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell15_11 : ShapeMonotone 15 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell15_12 : ShapeMonotone 15 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell15_13 : ShapeMonotone 15 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell15_14 : ShapeMonotone 15 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell15_15 : ShapeMonotone 15 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 15) (b := pointHi 15) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover15 : ShapeMonotone 15 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell15_0 lowCell15_1) (monotone_join lowCell15_2 lowCell15_3))
      (monotone_join (monotone_join lowCell15_4 lowCell15_5) (monotone_join lowCell15_6 lowCell15_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell15_8 lowCell15_9) (monotone_join lowCell15_10 lowCell15_11))
      (monotone_join (monotone_join lowCell15_12 lowCell15_13) (monotone_join lowCell15_14 lowCell15_15))))

private theorem lowCell16_0 : ShapeMonotone 16 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell16_1 : ShapeMonotone 16 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell16_2 : ShapeMonotone 16 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell16_3 : ShapeMonotone 16 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell16_4 : ShapeMonotone 16 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell16_5 : ShapeMonotone 16 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell16_6 : ShapeMonotone 16 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell16_7 : ShapeMonotone 16 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell16_8 : ShapeMonotone 16 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell16_9 : ShapeMonotone 16 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell16_10 : ShapeMonotone 16 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell16_11 : ShapeMonotone 16 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell16_12 : ShapeMonotone 16 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell16_13 : ShapeMonotone 16 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell16_14 : ShapeMonotone 16 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell16_15 : ShapeMonotone 16 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 16) (b := pointHi 16) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover16 : ShapeMonotone 16 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell16_0 lowCell16_1) (monotone_join lowCell16_2 lowCell16_3))
      (monotone_join (monotone_join lowCell16_4 lowCell16_5) (monotone_join lowCell16_6 lowCell16_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell16_8 lowCell16_9) (monotone_join lowCell16_10 lowCell16_11))
      (monotone_join (monotone_join lowCell16_12 lowCell16_13) (monotone_join lowCell16_14 lowCell16_15))))

private theorem lowCell17_0 : ShapeMonotone 17 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell17_1 : ShapeMonotone 17 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell17_2 : ShapeMonotone 17 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell17_3 : ShapeMonotone 17 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell17_4 : ShapeMonotone 17 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell17_5 : ShapeMonotone 17 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell17_6 : ShapeMonotone 17 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell17_7 : ShapeMonotone 17 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell17_8 : ShapeMonotone 17 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell17_9 : ShapeMonotone 17 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell17_10 : ShapeMonotone 17 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell17_11 : ShapeMonotone 17 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell17_12 : ShapeMonotone 17 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell17_13 : ShapeMonotone 17 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell17_14 : ShapeMonotone 17 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell17_15 : ShapeMonotone 17 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 17) (b := pointHi 17) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover17 : ShapeMonotone 17 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell17_0 lowCell17_1) (monotone_join lowCell17_2 lowCell17_3))
      (monotone_join (monotone_join lowCell17_4 lowCell17_5) (monotone_join lowCell17_6 lowCell17_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell17_8 lowCell17_9) (monotone_join lowCell17_10 lowCell17_11))
      (monotone_join (monotone_join lowCell17_12 lowCell17_13) (monotone_join lowCell17_14 lowCell17_15))))

private theorem lowCell18_0 : ShapeMonotone 18 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell18_1 : ShapeMonotone 18 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell18_2 : ShapeMonotone 18 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell18_3 : ShapeMonotone 18 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell18_4 : ShapeMonotone 18 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell18_5 : ShapeMonotone 18 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell18_6 : ShapeMonotone 18 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell18_7 : ShapeMonotone 18 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell18_8 : ShapeMonotone 18 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell18_9 : ShapeMonotone 18 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell18_10 : ShapeMonotone 18 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell18_11 : ShapeMonotone 18 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell18_12 : ShapeMonotone 18 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell18_13 : ShapeMonotone 18 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell18_14 : ShapeMonotone 18 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell18_15 : ShapeMonotone 18 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 18) (b := pointHi 18) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover18 : ShapeMonotone 18 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell18_0 lowCell18_1) (monotone_join lowCell18_2 lowCell18_3))
      (monotone_join (monotone_join lowCell18_4 lowCell18_5) (monotone_join lowCell18_6 lowCell18_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell18_8 lowCell18_9) (monotone_join lowCell18_10 lowCell18_11))
      (monotone_join (monotone_join lowCell18_12 lowCell18_13) (monotone_join lowCell18_14 lowCell18_15))))

private theorem lowCell19_0 : ShapeMonotone 19 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell19_1 : ShapeMonotone 19 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell19_2 : ShapeMonotone 19 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell19_3 : ShapeMonotone 19 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell19_4 : ShapeMonotone 19 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell19_5 : ShapeMonotone 19 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell19_6 : ShapeMonotone 19 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell19_7 : ShapeMonotone 19 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell19_8 : ShapeMonotone 19 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell19_9 : ShapeMonotone 19 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell19_10 : ShapeMonotone 19 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell19_11 : ShapeMonotone 19 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell19_12 : ShapeMonotone 19 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell19_13 : ShapeMonotone 19 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell19_14 : ShapeMonotone 19 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell19_15 : ShapeMonotone 19 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 19) (b := pointHi 19) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover19 : ShapeMonotone 19 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell19_0 lowCell19_1) (monotone_join lowCell19_2 lowCell19_3))
      (monotone_join (monotone_join lowCell19_4 lowCell19_5) (monotone_join lowCell19_6 lowCell19_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell19_8 lowCell19_9) (monotone_join lowCell19_10 lowCell19_11))
      (monotone_join (monotone_join lowCell19_12 lowCell19_13) (monotone_join lowCell19_14 lowCell19_15))))

private theorem lowCell20_0 : ShapeMonotone 20 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell20_1 : ShapeMonotone 20 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell20_2 : ShapeMonotone 20 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell20_3 : ShapeMonotone 20 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell20_4 : ShapeMonotone 20 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell20_5 : ShapeMonotone 20 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell20_6 : ShapeMonotone 20 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell20_7 : ShapeMonotone 20 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell20_8 : ShapeMonotone 20 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell20_9 : ShapeMonotone 20 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell20_10 : ShapeMonotone 20 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell20_11 : ShapeMonotone 20 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell20_12 : ShapeMonotone 20 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell20_13 : ShapeMonotone 20 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell20_14 : ShapeMonotone 20 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell20_15 : ShapeMonotone 20 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 20) (b := pointHi 20) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover20 : ShapeMonotone 20 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell20_0 lowCell20_1) (monotone_join lowCell20_2 lowCell20_3))
      (monotone_join (monotone_join lowCell20_4 lowCell20_5) (monotone_join lowCell20_6 lowCell20_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell20_8 lowCell20_9) (monotone_join lowCell20_10 lowCell20_11))
      (monotone_join (monotone_join lowCell20_12 lowCell20_13) (monotone_join lowCell20_14 lowCell20_15))))

private theorem lowCell21_0 : ShapeMonotone 21 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell21_1 : ShapeMonotone 21 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell21_2 : ShapeMonotone 21 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell21_3 : ShapeMonotone 21 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell21_4 : ShapeMonotone 21 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell21_5 : ShapeMonotone 21 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell21_6 : ShapeMonotone 21 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell21_7 : ShapeMonotone 21 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell21_8 : ShapeMonotone 21 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell21_9 : ShapeMonotone 21 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell21_10 : ShapeMonotone 21 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell21_11 : ShapeMonotone 21 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell21_12 : ShapeMonotone 21 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell21_13 : ShapeMonotone 21 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell21_14 : ShapeMonotone 21 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell21_15 : ShapeMonotone 21 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 21) (b := pointHi 21) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover21 : ShapeMonotone 21 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell21_0 lowCell21_1) (monotone_join lowCell21_2 lowCell21_3))
      (monotone_join (monotone_join lowCell21_4 lowCell21_5) (monotone_join lowCell21_6 lowCell21_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell21_8 lowCell21_9) (monotone_join lowCell21_10 lowCell21_11))
      (monotone_join (monotone_join lowCell21_12 lowCell21_13) (monotone_join lowCell21_14 lowCell21_15))))

private theorem lowCell22_0 : ShapeMonotone 22 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell22_1 : ShapeMonotone 22 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell22_2 : ShapeMonotone 22 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell22_3 : ShapeMonotone 22 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell22_4 : ShapeMonotone 22 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell22_5 : ShapeMonotone 22 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell22_6 : ShapeMonotone 22 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell22_7 : ShapeMonotone 22 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell22_8 : ShapeMonotone 22 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell22_9 : ShapeMonotone 22 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell22_10 : ShapeMonotone 22 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell22_11 : ShapeMonotone 22 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell22_12 : ShapeMonotone 22 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell22_13 : ShapeMonotone 22 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell22_14 : ShapeMonotone 22 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell22_15 : ShapeMonotone 22 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 22) (b := pointHi 22) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover22 : ShapeMonotone 22 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell22_0 lowCell22_1) (monotone_join lowCell22_2 lowCell22_3))
      (monotone_join (monotone_join lowCell22_4 lowCell22_5) (monotone_join lowCell22_6 lowCell22_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell22_8 lowCell22_9) (monotone_join lowCell22_10 lowCell22_11))
      (monotone_join (monotone_join lowCell22_12 lowCell22_13) (monotone_join lowCell22_14 lowCell22_15))))

private theorem lowCell23_0 : ShapeMonotone 23 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell23_1 : ShapeMonotone 23 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell23_2 : ShapeMonotone 23 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell23_3 : ShapeMonotone 23 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell23_4 : ShapeMonotone 23 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell23_5 : ShapeMonotone 23 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell23_6 : ShapeMonotone 23 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell23_7 : ShapeMonotone 23 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell23_8 : ShapeMonotone 23 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell23_9 : ShapeMonotone 23 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell23_10 : ShapeMonotone 23 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell23_11 : ShapeMonotone 23 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell23_12 : ShapeMonotone 23 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell23_13 : ShapeMonotone 23 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell23_14 : ShapeMonotone 23 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell23_15 : ShapeMonotone 23 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 23) (b := pointHi 23) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover23 : ShapeMonotone 23 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell23_0 lowCell23_1) (monotone_join lowCell23_2 lowCell23_3))
      (monotone_join (monotone_join lowCell23_4 lowCell23_5) (monotone_join lowCell23_6 lowCell23_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell23_8 lowCell23_9) (monotone_join lowCell23_10 lowCell23_11))
      (monotone_join (monotone_join lowCell23_12 lowCell23_13) (monotone_join lowCell23_14 lowCell23_15))))

private theorem lowCell24_0 : ShapeMonotone 24 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell24_1 : ShapeMonotone 24 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell24_2 : ShapeMonotone 24 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell24_3 : ShapeMonotone 24 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell24_4 : ShapeMonotone 24 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell24_5 : ShapeMonotone 24 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell24_6 : ShapeMonotone 24 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell24_7 : ShapeMonotone 24 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell24_8 : ShapeMonotone 24 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell24_9 : ShapeMonotone 24 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell24_10 : ShapeMonotone 24 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell24_11 : ShapeMonotone 24 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell24_12 : ShapeMonotone 24 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell24_13 : ShapeMonotone 24 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell24_14 : ShapeMonotone 24 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell24_15 : ShapeMonotone 24 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 24) (b := pointHi 24) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover24 : ShapeMonotone 24 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell24_0 lowCell24_1) (monotone_join lowCell24_2 lowCell24_3))
      (monotone_join (monotone_join lowCell24_4 lowCell24_5) (monotone_join lowCell24_6 lowCell24_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell24_8 lowCell24_9) (monotone_join lowCell24_10 lowCell24_11))
      (monotone_join (monotone_join lowCell24_12 lowCell24_13) (monotone_join lowCell24_14 lowCell24_15))))

private theorem lowCell25_0 : ShapeMonotone 25 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell25_1 : ShapeMonotone 25 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell25_2 : ShapeMonotone 25 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell25_3 : ShapeMonotone 25 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell25_4 : ShapeMonotone 25 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell25_5 : ShapeMonotone 25 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell25_6 : ShapeMonotone 25 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell25_7 : ShapeMonotone 25 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell25_8 : ShapeMonotone 25 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell25_9 : ShapeMonotone 25 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell25_10 : ShapeMonotone 25 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell25_11 : ShapeMonotone 25 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell25_12 : ShapeMonotone 25 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell25_13 : ShapeMonotone 25 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell25_14 : ShapeMonotone 25 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell25_15 : ShapeMonotone 25 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 25) (b := pointHi 25) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover25 : ShapeMonotone 25 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell25_0 lowCell25_1) (monotone_join lowCell25_2 lowCell25_3))
      (monotone_join (monotone_join lowCell25_4 lowCell25_5) (monotone_join lowCell25_6 lowCell25_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell25_8 lowCell25_9) (monotone_join lowCell25_10 lowCell25_11))
      (monotone_join (monotone_join lowCell25_12 lowCell25_13) (monotone_join lowCell25_14 lowCell25_15))))

private theorem lowCell26_0 : ShapeMonotone 26 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell26_1 : ShapeMonotone 26 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell26_2 : ShapeMonotone 26 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell26_3 : ShapeMonotone 26 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell26_4 : ShapeMonotone 26 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell26_5 : ShapeMonotone 26 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell26_6 : ShapeMonotone 26 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell26_7 : ShapeMonotone 26 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell26_8 : ShapeMonotone 26 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell26_9 : ShapeMonotone 26 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell26_10 : ShapeMonotone 26 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell26_11 : ShapeMonotone 26 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell26_12 : ShapeMonotone 26 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell26_13 : ShapeMonotone 26 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell26_14 : ShapeMonotone 26 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell26_15 : ShapeMonotone 26 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 26) (b := pointHi 26) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover26 : ShapeMonotone 26 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell26_0 lowCell26_1) (monotone_join lowCell26_2 lowCell26_3))
      (monotone_join (monotone_join lowCell26_4 lowCell26_5) (monotone_join lowCell26_6 lowCell26_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell26_8 lowCell26_9) (monotone_join lowCell26_10 lowCell26_11))
      (monotone_join (monotone_join lowCell26_12 lowCell26_13) (monotone_join lowCell26_14 lowCell26_15))))

private theorem lowCell27_0 : ShapeMonotone 27 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell27_1 : ShapeMonotone 27 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell27_2 : ShapeMonotone 27 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell27_3 : ShapeMonotone 27 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell27_4 : ShapeMonotone 27 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell27_5 : ShapeMonotone 27 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell27_6 : ShapeMonotone 27 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell27_7 : ShapeMonotone 27 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell27_8 : ShapeMonotone 27 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell27_9 : ShapeMonotone 27 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell27_10 : ShapeMonotone 27 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell27_11 : ShapeMonotone 27 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell27_12 : ShapeMonotone 27 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell27_13 : ShapeMonotone 27 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell27_14 : ShapeMonotone 27 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell27_15 : ShapeMonotone 27 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 27) (b := pointHi 27) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover27 : ShapeMonotone 27 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell27_0 lowCell27_1) (monotone_join lowCell27_2 lowCell27_3))
      (monotone_join (monotone_join lowCell27_4 lowCell27_5) (monotone_join lowCell27_6 lowCell27_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell27_8 lowCell27_9) (monotone_join lowCell27_10 lowCell27_11))
      (monotone_join (monotone_join lowCell27_12 lowCell27_13) (monotone_join lowCell27_14 lowCell27_15))))

private theorem lowCell28_0 : ShapeMonotone 28 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell28_1 : ShapeMonotone 28 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell28_2 : ShapeMonotone 28 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell28_3 : ShapeMonotone 28 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell28_4 : ShapeMonotone 28 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell28_5 : ShapeMonotone 28 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell28_6 : ShapeMonotone 28 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell28_7 : ShapeMonotone 28 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell28_8 : ShapeMonotone 28 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell28_9 : ShapeMonotone 28 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell28_10 : ShapeMonotone 28 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell28_11 : ShapeMonotone 28 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell28_12 : ShapeMonotone 28 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell28_13 : ShapeMonotone 28 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell28_14 : ShapeMonotone 28 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell28_15 : ShapeMonotone 28 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 28) (b := pointHi 28) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover28 : ShapeMonotone 28 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell28_0 lowCell28_1) (monotone_join lowCell28_2 lowCell28_3))
      (monotone_join (monotone_join lowCell28_4 lowCell28_5) (monotone_join lowCell28_6 lowCell28_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell28_8 lowCell28_9) (monotone_join lowCell28_10 lowCell28_11))
      (monotone_join (monotone_join lowCell28_12 lowCell28_13) (monotone_join lowCell28_14 lowCell28_15))))

private theorem lowCell29_0 : ShapeMonotone 29 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell29_1 : ShapeMonotone 29 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell29_2 : ShapeMonotone 29 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell29_3 : ShapeMonotone 29 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell29_4 : ShapeMonotone 29 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell29_5 : ShapeMonotone 29 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell29_6 : ShapeMonotone 29 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell29_7 : ShapeMonotone 29 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell29_8 : ShapeMonotone 29 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell29_9 : ShapeMonotone 29 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell29_10 : ShapeMonotone 29 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell29_11 : ShapeMonotone 29 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell29_12 : ShapeMonotone 29 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell29_13 : ShapeMonotone 29 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell29_14 : ShapeMonotone 29 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell29_15 : ShapeMonotone 29 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 29) (b := pointHi 29) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover29 : ShapeMonotone 29 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell29_0 lowCell29_1) (monotone_join lowCell29_2 lowCell29_3))
      (monotone_join (monotone_join lowCell29_4 lowCell29_5) (monotone_join lowCell29_6 lowCell29_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell29_8 lowCell29_9) (monotone_join lowCell29_10 lowCell29_11))
      (monotone_join (monotone_join lowCell29_12 lowCell29_13) (monotone_join lowCell29_14 lowCell29_15))))

private theorem lowCell30_0 : ShapeMonotone 30 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell30_1 : ShapeMonotone 30 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell30_2 : ShapeMonotone 30 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell30_3 : ShapeMonotone 30 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell30_4 : ShapeMonotone 30 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell30_5 : ShapeMonotone 30 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell30_6 : ShapeMonotone 30 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell30_7 : ShapeMonotone 30 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell30_8 : ShapeMonotone 30 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell30_9 : ShapeMonotone 30 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell30_10 : ShapeMonotone 30 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell30_11 : ShapeMonotone 30 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell30_12 : ShapeMonotone 30 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell30_13 : ShapeMonotone 30 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell30_14 : ShapeMonotone 30 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell30_15 : ShapeMonotone 30 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 30) (b := pointHi 30) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover30 : ShapeMonotone 30 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell30_0 lowCell30_1) (monotone_join lowCell30_2 lowCell30_3))
      (monotone_join (monotone_join lowCell30_4 lowCell30_5) (monotone_join lowCell30_6 lowCell30_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell30_8 lowCell30_9) (monotone_join lowCell30_10 lowCell30_11))
      (monotone_join (monotone_join lowCell30_12 lowCell30_13) (monotone_join lowCell30_14 lowCell30_15))))

private theorem lowCell31_0 : ShapeMonotone 31 (1/20) (47/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (1/20)) (r := (47/160))
    (by decide +kernel) ht

private theorem lowCell31_1 : ShapeMonotone 31 (47/160) (43/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (47/160)) (r := (43/80))
    (by decide +kernel) ht

private theorem lowCell31_2 : ShapeMonotone 31 (43/80) (25/32) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (43/80)) (r := (25/32))
    (by decide +kernel) ht

private theorem lowCell31_3 : ShapeMonotone 31 (25/32) (289/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (25/32)) (r := (289/320))
    (by decide +kernel) ht

private theorem lowCell31_4 : ShapeMonotone 31 (289/320) (41/40) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (289/320)) (r := (41/40))
    (by decide +kernel) ht

private theorem lowCell31_5 : ShapeMonotone 31 (41/40) (367/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (41/40)) (r := (367/320))
    (by decide +kernel) ht

private theorem lowCell31_6 : ShapeMonotone 31 (367/320) (203/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (367/320)) (r := (203/160))
    (by decide +kernel) ht

private theorem lowCell31_7 : ShapeMonotone 31 (203/160) (89/64) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (203/160)) (r := (89/64))
    (by decide +kernel) ht

private theorem lowCell31_8 : ShapeMonotone 31 (89/64) (121/80) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (89/64)) (r := (121/80))
    (by decide +kernel) ht

private theorem lowCell31_9 : ShapeMonotone 31 (121/80) (523/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (121/80)) (r := (523/320))
    (by decide +kernel) ht

private theorem lowCell31_10 : ShapeMonotone 31 (523/320) (217/128) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (523/320)) (r := (217/128))
    (by decide +kernel) ht

private theorem lowCell31_11 : ShapeMonotone 31 (217/128) (281/160) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (217/128)) (r := (281/160))
    (by decide +kernel) ht

private theorem lowCell31_12 : ShapeMonotone 31 (281/160) (1163/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (281/160)) (r := (1163/640))
    (by decide +kernel) ht

private theorem lowCell31_13 : ShapeMonotone 31 (1163/640) (601/320) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (1163/640)) (r := (601/320))
    (by decide +kernel) ht

private theorem lowCell31_14 : ShapeMonotone 31 (601/320) (1241/640) := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (601/320)) (r := (1241/640))
    (by decide +kernel) ht

private theorem lowCell31_15 : ShapeMonotone 31 (1241/640) 2 := by
  intro t ht
  exact shape_inc_sound (a := pointLo 31) (b := pointHi 31) (l := (1241/640)) (r := 2)
    (by decide +kernel) ht

private theorem lowCover31 : ShapeMonotone 31 (1/20) 2 :=
  (monotone_join
    (monotone_join
      (monotone_join (monotone_join lowCell31_0 lowCell31_1) (monotone_join lowCell31_2 lowCell31_3))
      (monotone_join (monotone_join lowCell31_4 lowCell31_5) (monotone_join lowCell31_6 lowCell31_7)))
    (monotone_join
      (monotone_join (monotone_join lowCell31_8 lowCell31_9) (monotone_join lowCell31_10 lowCell31_11))
      (monotone_join (monotone_join lowCell31_12 lowCell31_13) (monotone_join lowCell31_14 lowCell31_15))))

private theorem allLowCovers (j : Fin 32) : ShapeMonotone j (1/20) 2 := by
  fin_cases j
  · exact lowCover0
  · exact lowCover1
  · exact lowCover2
  · exact lowCover3
  · exact lowCover4
  · exact lowCover5
  · exact lowCover6
  · exact lowCover7
  · exact lowCover8
  · exact lowCover9
  · exact lowCover10
  · exact lowCover11
  · exact lowCover12
  · exact lowCover13
  · exact lowCover14
  · exact lowCover15
  · exact lowCover16
  · exact lowCover17
  · exact lowCover18
  · exact lowCover19
  · exact lowCover20
  · exact lowCover21
  · exact lowCover22
  · exact lowCover23
  · exact lowCover24
  · exact lowCover25
  · exact lowCover26
  · exact lowCover27
  · exact lowCover28
  · exact lowCover29
  · exact lowCover30
  · exact lowCover31

end

private theorem profile_comparisons_of_covers
    (leftEndpointCover : ShapeDominates 0 (11/2) 30 4000000)
    (rightEndpointCover : ShapeDominates 1 158 2 30)
    (allLowCovers : ∀ j : Fin 32, ShapeMonotone j (1/20) 2) :
    ProfileComparisons := by
  constructor
  · intro t ht
    simpa only [Rat.cast_ofNat] using
      (checked_path_cover (v := 158) (w := 30) (by norm_num) (by norm_num) check_path_separator ht)
  · intro v hv
    change v ∈ Icc (30:ℝ) 4000000 at hv
    have h : v ∈ Icc ((30:ℚ):ℝ) ((4000000:ℚ):ℝ) := by
      simpa only [Rat.cast_ofNat] using hv
    have hh := leftEndpointCover v h
    push_cast at hh
    exact hh
  · intro v hv
    change v ∈ Icc (2:ℝ) 30 at hv
    have h : v ∈ Icc ((2:ℚ):ℝ) ((30:ℚ):ℝ) := by
      simpa only [Rat.cast_ofNat] using hv
    have hh := rightEndpointCover v h
    push_cast at hh
    exact hh
  · intro t ht v hv
    obtain ⟨j,hlo,hhi⟩ := grid_cover ht
    have hm₀ := allLowCovers j t ⟨hlo,hhi⟩
    change MonotoneOn (profile t) (Icc ((↑(1/20:ℚ)):ℝ) ((2:ℚ):ℝ)) at hm₀
    have hm : MonotoneOn (profile t) (Icc ((1:ℝ)/20) 2) := by push_cast at hm₀; exact hm₀
    have hL := hm ⟨hv.1.le,hv.2.le⟩ (by norm_num : (2:ℝ) ∈ Icc (1/20) 2) hv.2.le
    have hR : profile t 2 < profile t (11/2) := by
      have h := checked_path_cover (v := 11/2) (w := 2) (by norm_num) (by norm_num)
        check_path_early ht
      push_cast at h
      exact h
    exact hL.trans_lt hR

private theorem exact_profile_comparisons : ProfileComparisons :=
  profile_comparisons_of_covers leftEndpointCover rightEndpointCover allLowCovers

private theorem exterior_loses (H : ProfileComparisons) {t v : ℝ} (ht : t ∈ Icc 0 1)
    (hv : 0 < v) (h : v ∉ Icc (2:ℝ) 4000000) : profile t v < profile t (11/2) := by
  obtain ⟨hp,hn⟩ := early_shape_witness ht
  rcases le_or_gt v (1/20) with hlow | hlow
  · exact (small_shape_upper t hv hlow).trans hp
  · rcases lt_or_ge v 2 with hm | hm
    · exact H.middle t ht v ⟨hlow,hm⟩
    · have hh : 4000000 ≤ v := by
        by_contra! hh
        exact h ⟨hm,hh.le⟩
      exact (large_shape_upper t hh).trans_lt hn

private theorem profile_winners (H : ProfileComparisons) :
    tStar ∈ Ioo (0:ℝ) 1 ∧ ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000,
      IsMaxOn (profile tStar) (Ioi 0) u ∧ IsMaxOn (profile tStar) (Ioi 0) v := by
  let F := clippedProfile
  let E := earlyShapes
  let G := lateShapes
  have hE : IsCompact E := isCompact_Icc
  have hG : IsCompact G := isCompact_Icc
  have he : E.Nonempty := ⟨11/2,by norm_num [E,earlyShapes]⟩
  have hg : G.Nonempty := ⟨158,by norm_num [G,lateShapes]⟩
  have hC : Continuous (fun p : ℝ × ℝ ↦ F p.1 p.2) := clipped_profile_continuous
  have hEP (v : ℝ) (hv : v ∈ E) (t : ℝ) : F t v = profile t v :=
    congrArg (profile t) (max_eq_left (show 2 ≤ v from hv.1))
  have hGP (v : ℝ) (hv : v ∈ G) (t : ℝ) : F t v = profile t v :=
    congrArg (profile t) (max_eq_left (show 2 ≤ v from (by norm_num : (2:ℝ) ≤ 30).trans hv.1))
  have hEPo (t : ℝ) :
      ∃ v ∈ E, IsMaxOn (F t) E v ∧ sSup (F t '' E) = F t v := by
    obtain ⟨x,hx,hm⟩ := hE.exists_isMaxOn he
      (hC.comp (continuous_const.prodMk continuous_id)).continuousOn
    exact ⟨x,hx,hm,(hm.isLUB hx).csSup_eq (he.image _)⟩
  have hGPo (t : ℝ) :
      ∃ v ∈ G, IsMaxOn (F t) G v ∧ sSup (F t '' G) = F t v := by
    obtain ⟨x,hx,hm⟩ := hG.exists_isMaxOn hg
      (hC.comp (continuous_const.prodMk continuous_id)).continuousOn
    exact ⟨x,hx,hm,(hm.isLUB hx).csSup_eq (hg.image _)⟩
  have hl : sSup (F 0 '' G) < sSup (F 0 '' E) := by
    obtain ⟨a,ha,ham,haa⟩ := hEPo 0
    obtain ⟨b,hb,hbm,hbb⟩ := hGPo 0
    rw [haa,hbb,hGP _ hb]
    have hx : (11/2:ℝ) ∈ E := by norm_num [E,earlyShapes]
    exact (H.left b hb).trans_le (by rw [← hEP _ hx]; exact ham hx)
  have hr : sSup (F 1 '' E) < sSup (F 1 '' G) := by
    obtain ⟨a,ha,ham,haa⟩ := hEPo 1
    obtain ⟨b,hb,hbm,hbb⟩ := hGPo 1
    rw [haa,hbb,hEP _ ha]
    have hx : (158:ℝ) ∈ G := by norm_num [G,lateShapes]
    exact (H.right a ha).trans_le (by rw [← hGP _ hx]; exact hbm hx)
  have hsep (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) (v : ℝ) (hv : v ∈ E ∩ G) :
      F t v < max (sSup (F t '' E)) (sSup (F t '' G)) := by
    have hv' : v = 30 := le_antisymm hv.1.2 hv.2.1
    obtain ⟨w,hw,hwm,heq⟩ := hGPo t
    rw [hEP _ hv.1,hv',heq]
    refine (H.separator t ht).trans_le ?_
    have h158 : (158:ℝ) ∈ G := by norm_num [G,lateShapes]
    rw [← hGP _ h158]
    exact (hwm h158).trans (le_max_right _ _)
  have hUnion : E ∪ G = Icc (2:ℝ) 4000000 := by
    ext v
    constructor
    · rintro (hv | hv)
      · exact ⟨hv.1,hv.2.trans (by norm_num)⟩
      · exact ⟨(by norm_num : (2:ℝ) ≤ 30).trans hv.1,hv.2⟩
    · intro h
      rcases le_total v 30 with hv | hv
      · exact Or.inl ⟨h.1,hv⟩
      · exact Or.inr ⟨hv,h.2⟩
  obtain ⟨hleast,ht,u,hu,v,hv,_,_,hum,hvm⟩ := CX2Crossing.least_profile_crossing F
    (D := E ∪ G) zero_lt_one hE hG he hg subset_union_left subset_union_right hC
    hsep (fun _ _ x hx ↦ (hx.2 hx.1).elim) hl hr
  change tStar ∈ Ioo (0:ℝ) 1 at ht
  change IsMaxOn (F tStar) (E ∪ G) u at hum
  change IsMaxOn (F tStar) (E ∪ G) v at hvm
  have hu' : u ∈ Ico (2:ℝ) 30 := ⟨hu.1.1,lt_of_le_of_ne hu.1.2 (fun hh ↦
    hu.2 (hh ▸ (by norm_num [G,lateShapes] : (30:ℝ) ∈ G)))⟩
  have hv' : v ∈ Ioc (30:ℝ) 4000000 := ⟨lt_of_le_of_ne hv.1.1 (fun hh ↦
    hv.2 (hh ▸ (by norm_num [E,earlyShapes] : (30:ℝ) ∈ E))), hv.1.2⟩
  refine ⟨ht,u,hu',v,hv',?_,?_⟩
  all_goals
    intro x hx
    by_cases h : x ∈ E ∪ G
    · have h' : 2 ≤ x := by rw [hUnion] at h; exact h.1
      have hs : F tStar x = profile tStar x := congrArg (profile tStar) (max_eq_left h')
      first
      | have he : F tStar x ≤ F tStar u := hum h
        rwa [hs,hEP u hu.1 tStar] at he
      | have he : F tStar x ≤ F tStar v := hvm h
        rwa [hs,hGP v hv.1 tStar] at he
    · have h' := exterior_loses H ⟨ht.1.le,ht.2.le⟩ hx (hUnion ▸ h)
      have he54 : (11/2:ℝ) ∈ E := by norm_num [E,earlyShapes]
      rw [← hEP _ he54] at h'
      first
      | have he : F tStar (11/2) ≤ F tStar u := hum (Or.inl he54)
        rw [hEP u hu.1 tStar] at he
        exact h'.le.trans he
      | have he : F tStar (11/2) ≤ F tStar v := hvm (Or.inl he54)
        rw [hGP v hv.1 tStar] at he
        exact h'.le.trans he

/-- The specified real crossing has two different df co-winners in
both the fitted all-free model and the unrestricted zero-center model. -/
theorem joint_winners :
    tStar ∈ Ioo (0:ℝ) 1 ∧
    ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ b > 0,
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (sample tStar) p.1 p.2.2 p.2.1
      let S := Ioi (0:ℝ) ×ˢ Ioi 0
      let K := fun p : ℝ × ℝ ↦ TDist.likelihood (sample tStar) 0 p.1 p.2
      IsMaxOn L D (0,a,u) ∧ IsMaxOn L D (0,b,v) ∧
        IsMaxOn K S (u,a) ∧ IsMaxOn K S (v,b) := by
  obtain ⟨ht,u,hu,v,hv,hmU,hmV⟩ := profile_winners exact_profile_comparisons
  have hu0 : 0 < u := zero_lt_two.trans_le hu.1
  have hv0 : 0 < v := by linarith [hv.1]
  let a := optimalScale tStar u
  let b := optimalScale tStar v
  have ha : 0 < a := optimal_scale_pos tStar hu0
  have hb : 0 < b := optimal_scale_pos tStar hv0
  refine ⟨ht,u,hu,v,hv,a,ha,b,hb,?_⟩
  intro D L S K
  have pointwise {z : ℝ} (hz : 0 < z) (hm : IsMaxOn (profile tStar) (Ioi 0) z) (q : ℝ) (hq : 0 < q) :
      TDist.logLik (sample tStar) 0 q (optimalScale tStar q) ≤
        TDist.logLik (sample tStar) 0 z (optimalScale tStar z) := by
    rw [profile_log tStar hq, profile_log tStar hz]
    exact mul_le_mul_of_nonneg_left (sub_le_sub_right (hm hq) _) (by norm_num)
  have hJoint {z : ℝ} (hz : 0 < z) (hm : IsMaxOn (profile tStar) (Ioi 0) z) :
      IsMaxOn L D (0,optimalScale tStar z,z) := by
    rintro ⟨m,s,q⟩ ⟨hs,hq⟩
    change exp (TDist.logLik (sample tStar) m q s) ≤ _
    apply exp_le_exp.mpr
    exact ((joint_best tStar hq) (show (m,s) ∈ (univ : Set ℝ) ×ˢ Ioi 0 from
      ⟨mem_univ _,hs⟩)).trans (pointwise hz hm q (zero_lt_one.trans_le hq))
  have hHeld {z : ℝ} (hz : 0 < z) (hm : IsMaxOn (profile tStar) (Ioi 0) z) :
      IsMaxOn K S (z,optimalScale tStar z) := by
    rintro ⟨q,s⟩ ⟨hq,hs⟩
    change exp (TDist.logLik (sample tStar) 0 q s) ≤ _
    apply exp_le_exp.mpr
    exact ((scale_best tStar hq) hs).trans (pointwise hz hm q hq)
  exact ⟨hJoint hu0 hmU,hJoint hv0 hmV,hHeld hu0 hmU,hHeld hv0 hmV⟩

/-- Weighted a.e. uniqueness and the two-level nonattainment branch join the
specified exact two-shape witness. -/
theorem lst_all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, (∀ i, x i = a ∨ x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.2 p.2.1
      ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
    (tStar ∈ Ioo (0:ℝ) 1 ∧
      ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ b > 0,
        let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
        let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (sample tStar) p.1 p.2.2 p.2.1
        IsMaxOn L D (0,a,u) ∧ IsMaxOn L D (0,b,v)) := by
  have h := AE7Student.lst_all_free w hw hn
  refine ⟨?_,h.2.2,?_⟩
  · filter_upwards [h.1] with x hx hCard
    have hx' := hx hCard
    dsimp only at hx' ⊢
    intro hAtt
    exact (hx' hAtt).1
  · obtain ⟨ht,u,hu,v,hv,a,ha,b,hb,hU,hV,_,_⟩ := joint_winners
    exact ⟨ht,u,hu,v,hv,a,ha,b,hb,hU,hV⟩

/-- Weighted a.e. uniqueness and the exact held-center escape branches join
the same exact two-shape witness. -/
theorem lst_mu {n : ℕ} (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (AE7Student.withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b / (2 : ℝ)^N)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p)) ∧
    (tStar ∈ Ioo (0:ℝ) 1 ∧
      ∃ u ∈ Ico (2:ℝ) 30, ∃ v ∈ Ioc (30:ℝ) 4000000, ∃ a > 0, ∃ c > 0,
        let D := Ioi (0:ℝ) ×ˢ Ioi 0
        let L := fun p : ℝ × ℝ ↦ TDist.likelihood (sample tStar) 0 p.1 p.2
        IsMaxOn L D (u,a) ∧ IsMaxOn L D (v,c)) := by
  have h := AE7Student.lst_mu b k w hw hn
  refine ⟨?_,?_,?_⟩
  · filter_upwards [h.1] with x hx hRadius
    have hx' := hx hRadius
    dsimp only at hx' ⊢
    intro hAtt
    exact (hx' hAtt).1
  · intro x
    exact ⟨(h.2 x).1,(h.2 x).2.1,(h.2 x).2.2.1⟩
  · obtain ⟨ht,u,hu,v,hv,a,ha,c,hc,_,_,hU,hV⟩ := joint_winners
    exact ⟨ht,u,hu,v,hv,a,ha,c,hc,hU,hV⟩

end

end UnivariateML.CX2StudentPath

end
