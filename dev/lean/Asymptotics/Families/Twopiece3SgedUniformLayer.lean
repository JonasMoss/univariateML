module
public import Asymptotics.Families.Twopiece3SgedUniformChart
public import Asymptotics.Families.Twopiece3UniformCounts
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3SgedUniformLayer
open Twopiece3SgedUniformChart Twopiece3UniformCounts Threshold

noncomputable def finiteCount {n : ℕ} (x : Fin n → ℝ) (A : Set ℝ) :=
  ∑ i,A.indicator (fun _ ↦ (1:ℝ)) (x i)

noncomputable def aboveCount {n : ℕ} (r : Fin n → ℝ) (t : ℝ) :=
  ∑ i, (Iio (r i)).indicator (fun _ ↦ (1:ℝ)) t

/-- Every interval of relative length t excludes at least 1-t of the
uniform support, split between its left and right edge bands. -/
theorem clamp_lengths {a b c w t : ℝ} (hab : a<b) (hw : w∈Ioo (0:ℝ) 1) (ht : 0≤t) :
    let W := b-a
    let l := c-w*W*t
    let r := c+(1-w)*W*t
    let p := max 0 (min 1 ((l-a)/W))
    let q := max 0 (min 1 ((b-r)/W))
    p∈Icc (0:ℝ) 1 ∧ q∈Icc (0:ℝ) 1 ∧ 1-t≤p+q := by
  let W := b-a
  have hW : 0<W := sub_pos.mpr hab
  let l := c-w*W*t
  let r := c+(1-w)*W*t
  let p := max 0 (min 1 ((l-a)/W))
  let q := max 0 (min 1 ((b-r)/W))
  have hp : p∈Icc (0:ℝ) 1 := ⟨le_max_left _ _,max_le zero_le_one (min_le_left _ _)⟩
  have hq : q∈Icc (0:ℝ) 1 := ⟨le_max_left _ _,max_le zero_le_one (min_le_left _ _)⟩
  refine ⟨hp,hq,?_⟩
  change 1-t≤p+q
  have he : (l-a)/W+(b-r)/W=1-t := by
    dsimp [l,r,W]
    field_simp [sub_ne_zero.mpr hab.ne']
    ring
  by_cases hL : 1≤(l-a)/W
  · have h : p=1 := by simp [p,min_eq_left hL]
    rw [h]
    linarith [hq.1]
  · by_cases hR : 1≤(b-r)/W
    · have h : q=1 := by simp [q,min_eq_left hR]
      rw [h]
      linarith [hp.1]
    · have hl : (l-a)/W≤p := by dsimp [p]; rw [min_eq_right (le_of_not_ge hL)]; exact le_max_right _ _
      have hr : (b-r)/W≤q := by dsimp [q]; rw [min_eq_right (le_of_not_ge hR)]; exact le_max_right _ _
      linarith only [he,hl,hr]

/-- The empirical tail bound controls every asymmetric distance
sublevel set, with no restriction keeping the width ratio away from 0 or 1. -/
theorem distance_count_lower {n : ℕ} (x : Fin n → ℝ) {a b B c w t k : ℝ}
    (hab : a<b) (hw : w∈Ioo (0:ℝ) 1) (ht : 0≤t) (hk : 0≤k)
    (hcount : ∀ r : Bool,∀ u∈Icc (0:ℝ) 1,
      k*(n:ℝ)*u-B≤finiteCount x (edge r a b u)) :
    k*(n:ℝ)*(1-t)-2*B≤aboveCount (fun i ↦ distance w (x i-c)/(b-a)) t := by
  let W := b-a
  have hW : 0<W := sub_pos.mpr hab
  let l := c-w*W*t
  let r := c+(1-w)*W*t
  let p := max 0 (min 1 ((l-a)/W))
  let q := max 0 (min 1 ((b-r)/W))
  obtain ⟨hp,hq,hsum⟩ := clamp_lengths (c:=c) hab hw ht
  change p∈Icc (0:ℝ) 1 at hp
  change q∈Icc (0:ℝ) 1 at hq
  change 1-t≤p+q at hsum
  have hL (z : ℝ) (hz : z∈edge false a b p) : z<l := by
    change z∈Ioo a (a+p*W) at hz
    have hp' : 0<p := by
      by_contra! hh
      have h := mul_nonpos_of_nonpos_of_nonneg hh hW.le
      linarith [hz.1,hz.2]
    have hh : p≤(l-a)/W := by
      dsimp [p] at hp' ⊢
      rw [max_eq_right (by
        by_contra! h
        rw [max_eq_left h.le] at hp'
        exact (lt_irrefl _ hp'))]
      exact min_le_right _ _
    have hd := (le_div_iff₀ hW).1 hh
    linarith [hz.2]
  have hR (z : ℝ) (hz : z∈edge true a b q) : r<z := by
    change z∈Ioo (b-q*W) b at hz
    have hq' : 0<q := by
      by_contra! hh
      have h := mul_nonpos_of_nonpos_of_nonneg hh hW.le
      linarith [hz.1,hz.2]
    have hh : q≤(b-r)/W := by
      dsimp [q] at hq' ⊢
      rw [max_eq_right (by
        by_contra! h
        rw [max_eq_left h.le] at hq'
        exact (lt_irrefl _ hq'))]
      exact min_le_right _ _
    have hd := (le_div_iff₀ hW).1 hh
    linarith [hz.1]
  have hlr : l≤r := by
    dsimp [l,r]
    nlinarith only [mul_nonneg hW.le ht]
  have hdistL (z : ℝ) (hz : z<l) : t<distance w (z-c)/W := by
    apply (lt_div_iff₀ hW).2
    have hz' : 0<c-z := by dsimp [l] at hz; nlinarith [mul_nonneg (mul_nonneg hw.1.le hW.le) ht]
    have h1 : W*t<(c-z)/w := (lt_div_iff₀ hw.1).2 (by dsimp [l] at hz; linarith)
    unfold distance
    rw [neg_sub,max_eq_left hz'.le,max_eq_right (by linarith : z-c≤0),zero_div,add_zero]
    linarith
  have hdistR (z : ℝ) (hz : r<z) : t<distance w (z-c)/W := by
    apply (lt_div_iff₀ hW).2
    have hz' : 0<z-c := by dsimp [r] at hz; nlinarith [mul_nonneg (mul_nonneg (sub_nonneg.mpr hw.2.le) hW.le) ht]
    have h1 : W*t<(z-c)/(1-w) := (lt_div_iff₀ (sub_pos.mpr hw.2)).2 (by dsimp [r] at hz; linarith)
    unfold distance
    rw [max_eq_right (by linarith : -(z-c)≤0),max_eq_left hz'.le,zero_div,zero_add]
    linarith
  have hpoint (i : Fin n) :
      (edge false a b p).indicator (fun _ ↦ (1:ℝ)) (x i)+
        (edge true a b q).indicator (fun _ ↦ (1:ℝ)) (x i)≤
          (Iio (distance w (x i-c)/W)).indicator (fun _ ↦ (1:ℝ)) t := by
    by_cases h : x i∈edge false a b p
    · have hn : x i∉edge true a b q := fun hh ↦ (not_lt_of_ge hlr) ((hR _ hh).trans (hL _ h))
      have ht' : t∈Iio (distance w (x i-c)/W) := hdistL _ (hL _ h)
      simp [indicator_of_mem h,indicator_of_notMem hn,indicator_of_mem ht']
    · rw [indicator_of_notMem h,zero_add]
      by_cases hh : x i∈edge true a b q
      · have ht' : t∈Iio (distance w (x i-c)/W) := hdistR _ (hR _ hh)
        simp [indicator_of_mem hh,indicator_of_mem ht']
      · rw [indicator_of_notMem hh]
        exact indicator_nonneg (fun _ _ ↦ zero_le_one) _
  have hs := Finset.sum_le_sum (fun (i : Fin n) (_ : i∈Finset.univ) ↦ hpoint i)
  rw [Finset.sum_add_distrib] at hs
  change finiteCount x (edge false a b p)+finiteCount x (edge true a b q)≤
    aboveCount (fun i ↦ distance w (x i-c)/W) t at hs
  have h := mul_le_mul_of_nonneg_left hsum (show 0≤k*(n:ℝ) by positivity)
  linarith only [hs,hcount false p hp,hcount true q hq,h]

/-- Layer-cake lower bound restricted to the interval [0,1]. The
integral of each truncated power indicator is at most its full power. -/
theorem layer_bound {n : ℕ} (r : Fin n → ℝ) {v A B : ℝ}
    (hv : 1≤v) (hr : ∀ i,0≤r i)
    (hc : ∀ t∈Ioo (0:ℝ) 1,A*(1-t)-B≤aboveCount r t) :
    A/(v+1)-B≤∑ i,(r i)^v := by
  have hvp : 0<v := zero_lt_one.trans_le hv
  let I := Ioo (0:ℝ) 1
  let k (t : ℝ) := v*t^(v-1)
  have hki : IntegrableOn k I := by
    apply (integrable_const v).mono' (by dsimp [k]; fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with t ht
    have hp : 0≤t^(v-1) := rpow_nonneg ht.1.le _
    rw [Real.norm_of_nonneg (mul_nonneg hvp.le hp)]
    exact mul_le_of_le_one_right hvp.le (rpow_le_one ht.1.le ht.2.le (by linarith))
  have hkti : IntegrableOn (fun t ↦ k t*t) I := by
    apply (integrable_const v).mono' (by dsimp [k]; fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with t ht
    have hp : 0≤t^(v-1) := rpow_nonneg ht.1.le _
    rw [Real.norm_of_nonneg (mul_nonneg (mul_nonneg hvp.le hp) ht.1.le)]
    exact (mul_le_of_le_one_right (mul_nonneg hvp.le hp) ht.2.le).trans
      (mul_le_of_le_one_right hvp.le (rpow_le_one ht.1.le ht.2.le (by linarith)))
  have hInt (a : ℝ) (ha : 0≤a) :
      (∫ t in Ioo (0:ℝ) a,k t)=a^v := by
    rw [integral_const_mul,← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le ha,
      integral_rpow (Or.inl (by linarith : -1<v-1))]
    rw [show v-1+1=v by ring,zero_rpow hvp.ne',sub_zero]
    field_simp [hvp.ne']
  have hI : (∫ t in I,k t)=1 := by rw [hInt 1 zero_le_one,one_rpow]
  have hIt : (∫ t in I,k t*t)=v/(v+1) := by
    have he : (fun t ↦ k t*t)=ᵐ[volume.restrict I] fun t ↦ v*t^v := by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with t ht
      dsimp [k]
      rw [mul_assoc,← rpow_add_one ht.1.ne',show v-1+1=v by ring]
    rw [integral_congr_ae he,integral_const_mul,← integral_Ioc_eq_integral_Ioo,
      ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1),integral_rpow (Or.inl (by linarith)),
      one_rpow,zero_rpow (by linarith : v+1≠0),sub_zero]
    ring
  have hi (i : Fin n) : IntegrableOn ((Iio (r i)).indicator k) I :=
    hki.indicator measurableSet_Iio
  have hsingle (i : Fin n) : (∫ t in I,(Iio (r i)).indicator k t)≤(r i)^v := by
    rw [integral_indicator measurableSet_Iio,Measure.restrict_restrict measurableSet_Iio]
    have hset : Iio (r i)∩I=Ioo 0 (min (r i) 1) := by
      ext t
      simp [I,lt_min_iff,and_left_comm,and_comm]
    rw [hset,hInt _ (le_min (hr i) zero_le_one)]
    exact rpow_le_rpow (le_min (hr i) zero_le_one) (min_le_left _ _) hvp.le
  have hform (t : ℝ) : k t*aboveCount r t=∑ i,(Iio (r i)).indicator k t := by
    unfold aboveCount
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : t∈Iio (r i) <;> simp [h]
  have hleft : IntegrableOn (fun t ↦ A*k t-A*(k t*t)-B*k t) I :=
    ((hki.const_mul A).sub (hkti.const_mul A)).sub (hki.const_mul B)
  have hmono : (∫ t in I,A*k t-A*(k t*t)-B*k t)≤∫ t in I,∑ i,(Iio (r i)).indicator k t := by
    apply integral_mono_ae hleft (integrable_finsetSum _ fun i _ ↦ hi i)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with t ht
    rw [← hform]
    have hh := mul_le_mul_of_nonneg_left (hc t ht) (show 0≤k t by dsimp [k]; positivity [ht.1])
    nlinarith only [hh]
  have heq : (∫ t in I,A*k t-A*(k t*t)-B*k t)=A*1-A*(v/(v+1))-B*1 := by
    calc
      _ = (∫ t in I,A*k t-A*(k t*t))-(∫ t in I,B*k t) :=
        integral_sub ((hki.const_mul A).sub (hkti.const_mul A)) (hki.const_mul B)
      _ = ((∫ t in I,A*k t)-(∫ t in I,A*(k t*t)))-(∫ t in I,B*k t) := by
        congr 1
        exact integral_sub (hki.const_mul A) (hkti.const_mul A)
      _ = _ := by simp only [integral_const_mul,hI,hIt]
  rw [heq,integral_finsetSum _ (fun i _ ↦ hi i)] at hmono
  have h := hmono.trans (Finset.sum_le_sum fun i _ ↦ hsingle i)
  have he : A*1-A*(v/(v+1))-B*1=A/(v+1)-B := by field_simp [show v+1≠0 by linarith]; ring
  rwa [he] at h

/-- The universal empirical power lower bound is independent of the
join, skew ratio and width profile. -/
theorem all_ratio_power_lower {n : ℕ} (x : Fin n → ℝ) {a b B c w v k : ℝ}
    (hab : a<b) (hw : w∈Ioo (0:ℝ) 1) (hv : 1≤v) (hk : 0≤k)
    (hcount : ∀ r : Bool,∀ u∈Icc (0:ℝ) 1,
      k*(n:ℝ)*u-B≤finiteCount x (edge r a b u)) :
    (k*(n:ℝ))/(v+1)-2*B≤∑ i,(distance w (x i-c)/(b-a))^v := by
  apply layer_bound _ hv
  · intro i
    unfold distance
    have hl : 0≤w := hw.1.le
    have hr : 0≤1-w := sub_nonneg.mpr hw.2.le
    positivity
  · intro t ht
    exact distance_count_lower x hab hw ht.1.le hk hcount

#print axioms all_ratio_power_lower
end Asymptotics.Twopiece3SgedUniformLayer
