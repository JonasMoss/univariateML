module
public import Asymptotics.Families.Twopiece2HeldUniformPeel
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3UniformCounts
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

noncomputable def count (s : IIDSample P ν) (n : ℕ) (A : Set ℝ) (w : Ω) :=
  ∑ i∈Finset.range n,A.indicator (fun _ ↦ (1:ℝ)) (s.obs i w)

theorem count_nonneg (s : IIDSample P ν) (n : ℕ) (A : Set ℝ) (w : Ω) :
    0≤count s n A w := Finset.sum_nonneg fun _ _ ↦ indicator_nonneg (fun _ _ ↦ zero_le_one) _

theorem count_mono (s : IIDSample P ν) (n : ℕ) {A B : Set ℝ} (h : A⊆B) (w : Ω) :
    count s n A w≤count s n B w := by
  apply Finset.sum_le_sum
  intro i _
  exact indicator_le_indicator_of_subset h (fun _ ↦ zero_le_one) _

theorem count_moments (s : IIDSample P ν) (n : ℕ) {A : Set ℝ} (hA : MeasurableSet A) :
    MemLp (count s n A) 2 P ∧
    (∫ w,count s n A w ∂P)=(n:ℝ)*ν.real A ∧
    variance (count s n A) P≤(n:ℝ)*ν.real A := by
  let f := A.indicator (fun _ : ℝ ↦ (1:ℝ))
  let X (i : ℕ) (w : Ω) := f (s.obs i w)
  have hf : Measurable f := measurable_const.indicator hA
  have hL : MemLp f 2 ν := MemLp.of_bound hf.aestronglyMeasurable 1
    (ae_of_all _ fun x ↦ by dsimp [f]; by_cases hx : x∈A <;> simp [hx])
  have hX (i : ℕ) : MemLp (X i) 2 P := (s.law i).memLp_fun_comp hL
  have hm (i : ℕ) : (∫ w,X i w ∂P)=ν.real A := by
    change (∫ w,(f ∘ s.obs i) w ∂P)=_
    rw [(s.law i).integral_comp hf.aestronglyMeasurable]
    simp [f,integral_indicator hA]
  have hs (i : ℕ) : (∫ w,X i w^2 ∂P)=ν.real A := by
    have he : (fun w ↦ X i w^2)=X i := by
      funext w
      dsimp [X,f]
      by_cases h : s.obs i w∈A <;> simp [h]
    rw [he,hm]
  have hind : iIndepFun X P := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : count s n A=∑ i∈Finset.range n,X i := by
    funext w
    simp [count,X,f,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i),?_,?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hm,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i∈Finset.range n,ν.real A := by
        apply Finset.sum_le_sum
        intro i _
        rw [variance_eq_sub (hX i)]
        change (∫ w,X i w^2 ∂P)-(∫ w,X i w ∂P)^2≤ν.real A
        rw [hs]
        exact sub_le_self _ (sq_nonneg _)
      _ = _ := by simp [nsmul_eq_mul]

theorem count_lower_tail (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    {A : Set ℝ} (hA : MeasurableSet A) (hp : 0<ν.real A) :
    P {w | count s n A w<19/20*((n:ℝ)*ν.real A)}
      ≤ENNReal.ofReal (400/((n:ℝ)*ν.real A)) := by
  obtain ⟨hL,hm,hV⟩ := count_moments s n hA
  let a := (n:ℝ)*ν.real A
  have ha : 0<a := mul_pos (Nat.cast_pos.mpr hn) hp
  have h := meas_ge_le_variance_div_sq hL (show 0<a/20 by positivity)
  rw [hm] at h
  refine (measure_mono (t:={w | a/20≤|count s n A w-a|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    change count s n A w<19/20*a at hw
    have hh : a/20≤ -(count s n A w-a) := by linarith
    exact hh.trans (neg_le_abs _)
  · calc
      _ ≤ a/(a/20)^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by field_simp [ha.ne']; ring

theorem count_lower_tail_general (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    {A : Set ℝ} (hA : MeasurableSet A) (hp : 0<ν.real A) {δ : ℝ} (hδ : δ<1) :
    P {w | count s n A w<δ*((n:ℝ)*ν.real A)}
      ≤ENNReal.ofReal ((1/(1-δ)^2)/((n:ℝ)*ν.real A)) := by
  obtain ⟨hL,hm,hV⟩ := count_moments s n hA
  let a := (n:ℝ)*ν.real A
  have ha : 0<a := mul_pos (Nat.cast_pos.mpr hn) hp
  have h := meas_ge_le_variance_div_sq hL (show 0<((1-δ)*a) from mul_pos (sub_pos.mpr hδ) ha)
  rw [hm] at h
  refine (measure_mono (t:={w | ((1-δ)*a)≤|count s n A w-a|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    change count s n A w<δ*a at hw
    have hh : ((1-δ)*a)≤ -(count s n A w-a) := by linarith
    exact hh.trans (neg_le_abs _)
  · calc
      _ ≤ a/(((1-δ)*a))^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by field_simp [ha.ne',show 1-δ≠0 by linarith]; ring

noncomputable def edge (right : Bool) (a b u : ℝ) :=
  if right then Ioo (b-u*(b-a)) b else Ioo a (a+u*(b-a))

theorem edge_measurable (r : Bool) (a b u : ℝ) : MeasurableSet (edge r a b u) := by
  cases r <;> simp [edge,measurableSet_Ioo]

theorem edge_mass {a b u : ℝ} (hab : a<b) (hu : u∈Icc (0:ℝ) 1) (r : Bool) :
    (uniformLaw a b).real (edge r a b u)=u := by
  have hwidth := sub_pos.mpr hab
  have h1 : 0≤u*(b-a) := mul_nonneg hu.1 hwidth.le
  have h2 : u*(b-a)≤b-a := mul_le_of_le_one_left hwidth.le hu.2
  cases r
  · change (uniformLaw a b).real (Ioo a (a+u*(b-a)))=u
    rw [uniform_mass hab le_rfl (by linarith) (by linarith)]
    field_simp [hwidth.ne']; ring
  · change (uniformLaw a b).real (Ioo (b-u*(b-a)) b)=u
    rw [uniform_mass hab (by linarith) le_rfl (by linarith)]
    field_simp [hwidth.ne']; ring

theorem edge_mono {a b u v : ℝ} (hab : a<b) (huv : u≤v) (r : Bool) :
    edge r a b u⊆edge r a b v := by
  have h := mul_le_mul_of_nonneg_right huv (sub_nonneg.mpr hab.le)
  cases r
  · exact Ioo_subset_Ioo le_rfl (by linarith)
  · exact Ioo_subset_Ioo (by linarith) le_rfl

omit [IsProbabilityMeasure ν] in
/-- Relative empirical edge-count lower bound simultaneously for all
lengths, with an additive allowance B for the first few contacts. -/
theorem edge_count_uniform {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) (r : Bool) :
    P {w | ∃ u∈Icc (0:ℝ) 1, count s n (edge r a b u) w < 9/10*(n:ℝ)*u-B}
      ≤ENNReal.ofReal (8000/B) := by
  let _ := uniformLaw_probability hab
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let u (k : ℕ) := B*(20/19:ℝ)^k/n
  let Bad (k : ℕ) := {w | u k≤1 ∧ count s n (edge r a b (u k)) w<19/20*((n:ℝ)*u k)}
  have hu (k : ℕ) : 0<u k := by dsimp [u]; positivity
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (400/B)*(19/20:ℝ≥0∞)^k := by
    by_cases hk : u k≤1
    · have hm := edge_mass hab ⟨(hu k).le,hk⟩ r
      have hp := count_lower_tail s hn (edge_measurable r a b (u k)) (by rw [hm]; exact hu k)
      rw [hm] at hp
      have he : 400/((n:ℝ)*u k)=400/B*(19/20:ℝ)^k := by
        dsimp [u]
        rw [show (19/20:ℝ)=(20/19:ℝ)⁻¹ by norm_num,inv_pow]
        field_simp [hB.ne',hn'.ne',show (20/19:ℝ)^k≠0 by positivity]
      have hsub : Bad k⊆{w | count s n (edge r a b (u k)) w<19/20*((n:ℝ)*u k)} := fun w hw ↦ hw.2
      refine (measure_mono hsub).trans (hp.trans ?_)
      rw [he,ENNReal.ofReal_mul (by positivity),ENNReal.ofReal_pow (by norm_num : 0≤(19/20:ℝ)),
        show ENNReal.ofReal (19/20:ℝ)=(19/20:ℝ≥0∞) by rw [ENNReal.ofReal_div_of_pos (by norm_num)]; norm_num]
    · have he : Bad k=∅ := by ext w; simp [Bad,hk]
      simp [he]
  have hunion : P (⋃ k,Bad k)≤ENNReal.ofReal (8000/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (400/B)*(19/20:ℝ≥0∞)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric]
      have he : (1-(19/20:ℝ≥0∞))⁻¹=20 := by
        rw [show (19/20:ℝ≥0∞)=ENNReal.ofReal (19/20:ℝ) by rw [ENNReal.ofReal_div_of_pos (by norm_num)]; norm_num,
          ← ENNReal.ofReal_one,← ENNReal.ofReal_sub _ (by norm_num : (0:ℝ)≤19/20),
          ← ENNReal.ofReal_inv_of_pos (by norm_num : (0:ℝ)<1-19/20)]
        norm_num
      rw [he,← ENNReal.ofReal_ofNat,← ENNReal.ofReal_mul (by positivity)]
      congr 1
      ring
  refine (measure_mono ?_).trans hunion
  rintro w ⟨t,ht,htbad⟩
  have htB : B≤(n:ℝ)*t := by
    by_contra! h
    have hnon := count_nonneg s n (edge r a b t) w
    linarith only [h,htbad,hnon,mul_nonneg hn'.le ht.1]
  have hratio : 1≤(n:ℝ)*t/B := (le_div_iff₀ hB).2 (by simpa using htB)
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hratio (by norm_num : (1:ℝ)<20/19)
  have hkt : u k≤t := by
    dsimp [u]
    apply (div_le_iff₀ hn').2
    have h := (le_div_iff₀ hB).mp hk
    nlinarith only [h]
  have hkt' : t<(20/19)*u k := by
    dsimp [u]
    have h := (div_lt_iff₀ hB).mp hk'
    rw [pow_succ] at h
    apply (mul_lt_mul_iff_of_pos_right hn').mp
    have he : (20/19:ℝ)*(B*(20/19:ℝ)^k/n)*(n:ℝ)=(20/19)*B*(20/19:ℝ)^k := by field_simp [hn'.ne']
    rw [he]
    nlinarith only [h]
  have hmono := count_mono s n (edge_mono hab hkt r) w
  apply mem_iUnion.mpr
  refine ⟨k,hkt.trans ht.2,?_⟩
  have hcoef : 9/10*(n:ℝ)*t≤19/20*((n:ℝ)*u k) := by
    have h := mul_lt_mul_of_pos_left hkt' hn'
    nlinarith only [h,mul_nonneg hn'.le (hu k).le]
  linarith only [hmono,htbad,hcoef,hB]

omit [IsProbabilityMeasure ν] in
/-- Relative empirical edge-count lower bound simultaneously for all
lengths, with an additive allowance B for the first few contacts. -/
theorem edge_count_uniform_general {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) {n : ℕ} (hn : 0<n)
    {B δ : ℝ} (hB : 0<B) (hδ : δ∈Ioo (0:ℝ) 1) (r : Bool) :
    P {w | ∃ u∈Icc (0:ℝ) 1, count s n (edge r a b u) w < δ^2*(n:ℝ)*u-B}
      ≤ENNReal.ofReal ((1/(1-δ)^3)/B) := by
  let _ := uniformLaw_probability hab
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let u (k : ℕ) := B*(δ⁻¹:ℝ)^k/n
  let Bad (k : ℕ) := {w | u k≤1 ∧ count s n (edge r a b (u k)) w<δ*((n:ℝ)*u k)}
  have hu (k : ℕ) : 0<u k := by dsimp [u]; exact div_pos (mul_pos hB (pow_pos (inv_pos.mpr hδ.1) _)) hn'
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal ((1/(1-δ)^2)/B)*(ENNReal.ofReal δ)^k := by
    by_cases hk : u k≤1
    · have hm := edge_mass hab ⟨(hu k).le,hk⟩ r
      have hp := count_lower_tail_general s hn (edge_measurable r a b (u k)) (by rw [hm]; exact hu k) hδ.2
      rw [hm] at hp
      have he : (1/(1-δ)^2)/((n:ℝ)*u k)=(1/(1-δ)^2)/B*δ^k := by
        dsimp [u]
        rw [inv_pow]
        field_simp [hB.ne',hn'.ne',hδ.1.ne',(pow_pos hδ.1 k).ne',show 1-δ≠0 by linarith [hδ.2]]
      have hsub : Bad k⊆{w | count s n (edge r a b (u k)) w<δ*((n:ℝ)*u k)} := fun w hw ↦ hw.2
      refine (measure_mono hsub).trans (hp.trans ?_)
      rw [he,ENNReal.ofReal_mul (by positivity),ENNReal.ofReal_pow hδ.1.le]
    · have he : Bad k=∅ := by ext w; simp [Bad,hk]
      simp [he]
  have hunion : P (⋃ k,Bad k)≤ENNReal.ofReal ((1/(1-δ)^3)/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal ((1/(1-δ)^2)/B)*(ENNReal.ofReal δ)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric]
      have he : (1-ENNReal.ofReal δ)⁻¹=ENNReal.ofReal ((1-δ)⁻¹) := by
        rw [← ENNReal.ofReal_one,← ENNReal.ofReal_sub _ hδ.1.le,
          ENNReal.ofReal_inv_of_pos (sub_pos.mpr hδ.2)]
      rw [he,← ENNReal.ofReal_mul (by positivity)]
      congr 1
      field_simp [hB.ne',show 1-δ≠0 by linarith [hδ.2]]
  refine (measure_mono ?_).trans hunion
  rintro w ⟨t,ht,htbad⟩
  have htB : B≤(n:ℝ)*t := by
    by_contra! h
    have hnon := count_nonneg s n (edge r a b t) w
    have hd : δ^2≤1 := (sq_le_one_iff_abs_le_one δ).2 (by rw [abs_of_pos hδ.1]; exact hδ.2.le)
    have hh := mul_le_mul_of_nonneg_right hd (mul_nonneg hn'.le ht.1)
    nlinarith only [h,htbad,hnon,hh]
  have hratio : 1≤(n:ℝ)*t/B := (le_div_iff₀ hB).2 (by simpa using htB)
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hratio (one_lt_inv₀ hδ.1 |>.2 hδ.2)
  have hkt : u k≤t := by
    dsimp [u]
    apply (div_le_iff₀ hn').2
    have h := (le_div_iff₀ hB).mp hk
    nlinarith only [h]
  have hkt' : t<δ⁻¹*u k := by
    dsimp [u]
    have h := (div_lt_iff₀ hB).mp hk'
    rw [pow_succ] at h
    apply (mul_lt_mul_iff_of_pos_right hn').mp
    have he : (δ⁻¹:ℝ)*(B*(δ⁻¹:ℝ)^k/n)*(n:ℝ)=δ⁻¹*B*(δ⁻¹:ℝ)^k := by field_simp [hn'.ne']
    rw [he]
    nlinarith only [h]
  have hmono := count_mono s n (edge_mono hab hkt r) w
  apply mem_iUnion.mpr
  refine ⟨k,hkt.trans ht.2,?_⟩
  have hcoef : δ^2*(n:ℝ)*t≤δ*((n:ℝ)*u k) := by
    have hh := mul_lt_mul_of_pos_left hkt' (mul_pos (sq_pos_of_pos hδ.1) hn')
    have he : δ^2*(n:ℝ)*(δ⁻¹*u k)=δ*((n:ℝ)*u k) := by field_simp [hδ.1.ne']
    rw [he] at hh
    exact hh.le
  linarith only [hmono,htbad,hcoef,hB]

#print axioms edge_count_uniform
end Asymptotics.Twopiece3UniformCounts
