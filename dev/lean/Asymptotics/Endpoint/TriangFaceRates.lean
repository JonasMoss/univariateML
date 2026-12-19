module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Endpoint.TriangFace
import all Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Edge.General
import Mathlib.Analysis.SpecificLimits.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

open Edge.Gaussian (fixed_curvature_cutoff two_scale_inverse_change secant_square_bound inverse_linearization_point)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The right-edge CDF (strict counts, as required by the mode equation). -/
theorem face_tail_mass {a b t : ℝ} (hab : a<b) (ht : 0≤t) (htw : t≤b-a) :
    (law (a,b,b)).real (Ioi (b-t)) = 2*t/(b-a)-t^2/(b-a)^2 := by
  have he := law_reflect a b b
  rw [sub_self] at he
  have hmap : (law (a,b,b)).map (fun x ↦ b-x) (Iio t) =
      law (a,b,b) (Ioi (b-t)) := by
    rw [Measure.map_apply (by fun_prop) measurableSet_Iio]
    congr 1
    ext x
    change b-x<t ↔ b-t<x
    constructor <;> intro h <;> linarith
  rw [he] at hmap
  have hn : NullSingletonClass (law (0,b-a,0)) := by unfold law; infer_instance
  have hset : law (0,b-a,0) (Iio t) = law (0,b-a,0) (Iic t) := by
    apply measure_congr
    have hne : ∀ᵐ x ∂law (0,b-a,0), x ≠ t := by rw [ae_iff]; simp
    filter_upwards [hne] with x hx
    change x<t ↔ x≤t
    exact ⟨le_of_lt,fun h ↦ lt_of_le_of_ne h hx⟩
  have hc := collision_left_cdf (sub_pos.mpr hab) ht htw
  change ((law (a,b,b)) (Ioi (b-t))).toReal = _
  rw [← hmap,hset]
  exact hc

theorem face_tail_mass_upper {a b t : ℝ} (hab : a<b) (ht : 0≤t) :
    (law (a,b,b)).real (Ioi (b-t)) ≤ 2*t/(b-a) := by
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  by_cases h : t≤b-a
  · rw [face_tail_mass hab ht h]
    exact sub_le_self _ (div_nonneg (sq_nonneg _) (sq_nonneg _))
  · have h1 : (law (a,b,b)).real (Ioi (b-t)) ≤ 1 := by
      rw [← probReal_univ (μ := law (a,b,b))]
      exact measureReal_mono (subset_univ _)
    apply h1.trans
    apply (le_div_iff₀ (sub_pos.mpr hab)).mpr
    linarith

theorem tail_count_mono {ν : Measure ℝ} (s : IIDSample P ν)
    (n : ℕ) (ω : Ω) (b : ℝ) :
    Monotone (fun t : ℝ ↦ countSet s (Ioi (b-t)) n ω) := by
  intro t u htu
  unfold countSet
  apply Finset.sum_le_sum
  intro i _
  by_cases h : b-t < s.obs i ω
  · have h' : b-u < s.obs i ω := by linarith
    simp [h,h']
  · by_cases h' : b-u<s.obs i ω <;> simp [h,h']

/-- Geometric-grid count control down to windows of width M/n.
This works for strict tail counts and uses binomial variances, not DKW. -/
theorem face_tail_grid {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {n : ℕ} (hn : 0<n)
    {M ε q : ℝ} (hM : 0<M) (hε : 0<ε) (hq : 1<q) :
    P {ω | ¬ ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j} ≤
      ENNReal.ofReal ((2/(b-a)/(ε^2*M))*(1-q⁻¹)⁻¹) := by
  letI := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  have hqp : 0<q := by linarith
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let E (j : ℕ) := {ω |
    ε*M*q^j ≤ |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
      (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))|}
  have hE (j : ℕ) :
      P (E j) ≤ ENNReal.ofReal ((2/(b-a)/(ε^2*M))*q⁻¹^j) := by
    have h := countSet_tail s (measurableSet_Ioi (a := b-M*q^j/(n:ℝ))) n
      (show 0<ε*M*q^j by positivity)
    apply h.trans
    apply ENNReal.ofReal_le_ofReal
    have ht := face_tail_mass_upper hab (show 0≤M*q^j/(n:ℝ) by positivity)
    have h' := mul_le_mul_of_nonneg_left ht hn'.le
    calc
      _ ≤ ((n:ℝ)*(2*(M*q^j/(n:ℝ))/(b-a)))/(ε*M*q^j)^2 :=
        div_le_div_of_nonneg_right h' (sq_nonneg _)
      _ = _ := by
        rw [inv_pow]
        field_simp [hε.ne',hM.ne',hn'.ne',sub_ne_zero.mpr hab.ne',pow_ne_zero _ hqp.ne']
        <;> ring
  have hs : Summable (fun j : ℕ ↦ (2/(b-a)/(ε^2*M))*q⁻¹^j) :=
    (summable_geometric_of_lt_one (inv_nonneg.mpr hqp.le)
      ((inv_lt_one₀ hqp).mpr hq)).mul_left _
  have hsub : {ω | ¬ ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j} ⊆ ⋃ j,E j := by
    intro ω hw
    push Not at hw
    obtain ⟨j,hj⟩ := hw
    exact mem_iUnion.mpr ⟨j,hj.le⟩
  calc
    _ ≤ P (⋃ j,E j) := measure_mono hsub
    _ ≤ ∑' j,P (E j) := measure_iUnion_le _
    _ ≤ ∑' j,ENNReal.ofReal ((2/(b-a)/(ε^2*M))*q⁻¹^j) := by
      exact ENNReal.tsum_le_tsum hE
    _ = _ := by
      rw [← ENNReal.ofReal_tsum_of_nonneg (fun j ↦ by positivity) hs,
        tsum_mul_left,tsum_geometric_of_lt_one (inv_nonneg.mpr hqp.le)
          ((inv_lt_one₀ hqp).mpr hq)]

/-- Interpolate the grid control on sufficiently short right windows. -/
theorem face_tail_grid_interpolate {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) {n : ℕ} (hn : 0<n) (ω : Ω)
    {M : ℝ} (hM : 0<M)
    (hgrid : ∀ j : ℕ,
      |countSet s (Ioi (b-M*(101/100:ℝ)^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*(101/100:ℝ)^j/(n:ℝ)))|
        ≤ (1/(100*(b-a)))*M*(101/100:ℝ)^j)
    {t : ℝ} (ht : M/(n:ℝ) ≤ t) (htw : t≤(b-a)/100) :
    (195/100:ℝ)*(n:ℝ)*t/(b-a) ≤ countSet s (Ioi (b-t)) n ω ∧
    countSet s (Ioi (b-t)) n ω ≤ (205/100:ℝ)*(n:ℝ)*t/(b-a) := by
  let q : ℝ := 101/100
  have hq : 1<q := by norm_num [q]
  have hqp : 0<q := by linarith
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hd : 0<b-a := sub_pos.mpr hab
  have hratio : 1≤t/(M/(n:ℝ)) := (one_le_div (div_pos hM hn')).mpr ht
  obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near hratio hq
  let l := M*q^j/(n:ℝ)
  let r := M*q^(j+1)/(n:ℝ)
  have hl : 0<l := by dsimp [l]; positivity
  have hr : 0<r := by dsimp [r]; positivity
  have hl' : l≤t := by
    have h := (le_div_iff₀ (div_pos hM hn')).mp hj
    dsimp [l]
    convert h using 1 <;> ring
  have hr' : t≤r := by
    have h := (div_lt_iff₀ (div_pos hM hn')).mp hj'
    dsimp [r]
    exact (show t < M*q^(j+1)/(n:ℝ) by
      rw [mul_comm M,mul_div_assoc]; exact h).le
  have he : r=q*l := by dsimp [r,l]; rw [pow_succ]; ring
  have hlw : l≤b-a := by linarith
  have hrw : r≤b-a := by
    rw [he]
    have hq' : q=101/100 := rfl
    rw [hq']
    linarith
  have hlgrid := hgrid j
  have hrgrid := hgrid (j+1)
  change |countSet s (Ioi (b-l)) n ω-(n:ℝ)*(law (a,b,b)).real (Ioi (b-l))| ≤
    (1/(100*(b-a)))*M*q^j at hlgrid
  change |countSet s (Ioi (b-r)) n ω-(n:ℝ)*(law (a,b,b)).real (Ioi (b-r))| ≤
    (1/(100*(b-a)))*M*q^(j+1) at hrgrid
  rw [face_tail_mass hab hl.le hlw] at hlgrid
  have hrg := face_tail_mass_upper hab hr.le
  have hle : (n:ℝ)*(law (a,b,b)).real (Ioi (b-r)) ≤ (n:ℝ)*(2*r/(b-a)) :=
    mul_le_mul_of_nonneg_left hrg hn'.le
  have hel : M*q^j=(n:ℝ)*l := by dsimp [l]; field_simp
  have her : M*q^(j+1)=(n:ℝ)*r := by dsimp [r]; field_simp
  rw [mul_assoc,hel] at hlgrid
  rw [mul_assoc,her] at hrgrid
  have hsmall : l^2/(b-a)^2 ≤ l/(100*(b-a)) := by
    have h := mul_le_mul_of_nonneg_left (show l≤(b-a)/100 by linarith) hl.le
    apply (div_le_iff₀ (sq_pos_of_pos hd)).mpr
    rw [show l/(100*(b-a))*(b-a)^2=l*(b-a)/100 by field_simp]
    nlinarith
  rw [show 1/(100*(b-a)) = (1/100:ℝ)/(b-a) by field_simp] at hlgrid hrgrid
  have hlow := (abs_le.mp hlgrid).1
  have hupp := (abs_le.mp hrgrid).2
  have hsm := mul_le_mul_of_nonneg_left hsmall hn'.le
  rw [show l/(100*(b-a))=l/100/(b-a) by field_simp] at hsm
  have hL : (198/100:ℝ)*(n:ℝ)*l/(b-a) ≤ countSet s (Ioi (b-l)) n ω := by
    ring_nf at hlow hsm ⊢
    linarith only [hlow,hsm]
  have hR : countSet s (Ioi (b-r)) n ω ≤ (201/100:ℝ)*(n:ℝ)*r/(b-a) := by
    ring_nf at hupp hle ⊢
    linarith only [hupp,hle]
  have hL' := tail_count_mono s n ω b hl'
  have hR' := tail_count_mono s n ω b hr'
  have hql : t≤q*l := he ▸ hr'
  have hqr : r≤q*t := he ▸ mul_le_mul_of_nonneg_left hl' hqp.le
  constructor
  · apply le_trans _ (hL.trans hL')
    apply (div_le_div_iff_of_pos_right hd).mpr
    have h := mul_le_mul_of_nonneg_left hql hn'.le
    dsimp [q] at h
    nlinarith
  · apply (hR'.trans hR).trans
    apply (div_le_div_iff_of_pos_right hd).mpr
    have h := mul_le_mul_of_nonneg_left hqr hn'.le
    dsimp [q] at h
    nlinarith

/-- Upper score written only in terms of observations strictly above the mode. -/
theorem falling_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i, if c<x i then (b-x i)⁻¹ else 0) =
      (n:ℝ)/(b-a)+(∑ i, if c<x i then (1:ℝ) else 0)/(b-c) := by
  have h := right_score_zero ha hb x hx hm
  have he (i : Fin n) : rightRem (a,b,c) (x i) =
    (b-a)⁻¹ + (if c<x i then (b-c)⁻¹ else (b-x i)⁻¹) := by
    rw [rightRem_min]
    by_cases hi : c<x i
    · rw [min_eq_right hi.le,if_pos hi]
    · rw [min_eq_left (le_of_not_gt hi),if_neg hi]
  simp_rw [he] at h
  have hk (i : Fin n) :
      (if c<x i then (b-c)⁻¹ else (b-x i)⁻¹) =
      (if c<x i then (1:ℝ) else 0)*(b-c)⁻¹ +
      (b-x i)⁻¹-(if c<x i then (b-x i)⁻¹ else 0) := by
    split <;> simp
  simp_rw [hk,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  simp_rw [Finset.sum_add_distrib,← Finset.sum_mul] at h
  rw [div_eq_mul_inv,div_eq_mul_inv]
  linarith only [h]

/-- Absolute bracket for the strict count above the mode. -/
theorem falling_count_bracket {n : ℕ} (hn : 0<n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hinj : Function.Injective x) (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    |(∑ i, if c<x i then (1:ℝ) else 0)-(n:ℝ)*(b-c)/(b-a)|≤1 := by
  have h := finite_mode_bound hn ha hb x hx hinj hm
  have he (i : Fin n) : (if c<x i then (1:ℝ) else 0) =
      1-(if x i≤c then 1 else 0) := by
    by_cases h : c<x i
    · simp [h,not_le_of_gt h]
    · simp [h,le_of_not_gt h]
  simp_rw [he,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,mul_one]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have h' := mul_le_mul_of_nonneg_right h hn'.le
  nth_rw 2 [← abs_of_pos hn'] at h'
  rw [← abs_mul,show 1/(n:ℝ)*(n:ℝ)=1 by field_simp,
    show (((∑ i, if x i≤c then (1:ℝ) else 0)/(n:ℝ)-(c-a)/(b-a))*(n:ℝ)) =
      -((n:ℝ)-(∑ i, if x i≤c then (1:ℝ) else 0)-(n:ℝ)*(b-c)/(b-a)) by
      field_simp [sub_ne_zero.mpr (ha.trans hb).ne']; ring,abs_neg] at h'
  exact h'

/-- Algebraic exclusion of a large intermediate-window mode error. The
two-bin upper bound on the right score avoids integration of the empirical
tail process. W is fitted width, t is true-upper-endpoint minus mode,
U is fitted-upper-endpoint minus truth, K and J are the two tail counts. -/
theorem face_large_gap_contradiction {N d W t U K J R : ℝ}
    (hN : 0<N) (hd : 0<d) (ht : 0<t) (hW : 0<W) (hT : 0<U+t)
    (hw1 : (99/100:ℝ)*d≤W) (hw2 : W≤(101/100:ℝ)*d)
    (hlarge : 100≤N*t/d)
    (hk1 : (195/100:ℝ)*N*t/d≤K) (hk2 : K≤(205/100:ℝ)*N*t/d)
    (hj1 : (975/1000:ℝ)*N*t/d≤J) (hj2 : J≤(1025/1000:ℝ)*N*t/d)
    (hbr : |K-N*(U+t)/W|≤1)
    (hs : R=N/W+K/(U+t))
    (hR : ∀ hU : 0<U, R≤J/U+(K-J)/(U+t/2)) :
    False := by
  have hV : 0<N*t/d := div_pos (mul_pos hN ht) hd
  have hbrL := (abs_le.mp hbr).2
  have hbrR := (abs_le.mp hbr).1
  have hL : K-1≤N*(U+t)/W := by linarith
  have hR' : N*(U+t)/W≤K+1 := by linarith
  have hK1 : (194/100:ℝ)*N*t/d≤K-1 := by
    ring_nf at hk1 ⊢
    ring_nf at hlarge
    linarith
  have hK2 : K+1≤(100/99:ℝ)*K := by
    ring_nf at hk1 hlarge
    linarith
  have hLT := (le_div_iff₀ hW).mp (hK1.trans hL)
  have hL2 := mul_le_mul_of_nonneg_left hw1 (show 0≤(194/100:ℝ)*N*t/d by positivity)
  have hLL := hL2.trans hLT
  rw [show (194/100:ℝ)*N*t/d*((99/100:ℝ)*d)=(19206/10000:ℝ)*N*t by field_simp; ring] at hLL
  have hU : (92/100:ℝ)*t≤U := by
    apply le_of_mul_le_mul_left _ hN
    nlinarith only [hLL,mul_pos hN ht]
  have hUp : 0<U := (mul_pos (by norm_num) ht).trans_le hU
  have hRt := hR hUp
  have hj0 : 0≤J := (by positivity : 0≤(975/1000:ℝ)*N*t/d).trans hj1
  have hkJ : K-J≤(1075/1000:ℝ)*N*t/d := by
    ring_nf at hk2 hj1 ⊢
    linarith
  have hRb1 : J/U≤(1025/1000:ℝ)*N*t/d/((92/100:ℝ)*t) := by
    apply (div_le_div_of_nonneg_left hj0 (mul_pos (by norm_num) ht) hU).trans
    exact div_le_div_of_nonneg_right hj2 (by positivity)
  have hRb2 : (K-J)/(U+t/2)≤(1075/1000:ℝ)*N*t/d/((142/100:ℝ)*t) := by
    refine (div_le_div_of_nonneg_right hkJ (by positivity)).trans ?_
    exact div_le_div_of_nonneg_left (by positivity) (by positivity) (by linarith)
  have hUpR := (hRt.trans (add_le_add hRb1 hRb2))
  rw [show (1025/1000:ℝ)*N*t/d/((92/100:ℝ)*t)=(1025/920:ℝ)*(N/d) by field_simp; norm_num,
      show (1075/1000:ℝ)*N*t/d/((142/100:ℝ)*t)=(1075/1420:ℝ)*(N/d) by field_simp; norm_num] at hUpR
  have hUpper : R≤(19/10:ℝ)*(N/d) := by
    linarith only [hUpR,div_pos hN hd]
  have hRT : N*(U+t)≤(100/99:ℝ)*K*W := (div_le_iff₀ hW).mp (hR'.trans hK2)
  have hLowK : (99/100:ℝ)*(N/W)≤K/(U+t) := by
    apply (le_div_iff₀ hT).mpr
    have he : (99/100:ℝ)*(N/W)*(U+t) = ((99/100:ℝ)*N*(U+t))/W := by ring
    rw [he]
    apply (div_le_iff₀ hW).mpr
    nlinarith only [hRT]
  have hLowN : (100/101:ℝ)*(N/d)≤N/W := by
    have h := div_le_div_of_nonneg_left hN.le hW hw2
    convert h using 1 <;> field_simp
  rw [hs] at hUpper
  have hLow := add_le_add hLowN (hLowK.trans' (mul_le_mul_of_nonneg_left hLowN (by norm_num : 0≤(99/100:ℝ))))
  linarith only [hUpper,hLow,div_pos hN hd]

/-- The mode cannot lie above every observation; in particular it cannot
exceed the true right endpoint on a supported sample. -/
theorem face_mode_le_truth {n : ℕ} (hn : 0<n) {A B C b : ℝ}
    (ha : A<C) (hb : C≤B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (A,B,C)) : C≤b := by
  by_contra! h
  have hab : A<b := (hx ⟨0,hn⟩).1.trans (hx ⟨0,hn⟩).2
  have hq : (A,B,b) ∈ domain := ⟨hab.trans_le (h.le.trans hb),hab.le,h.le.trans hb⟩
  have hstrict (i : Fin n) : density (A,B,C) (x i) < density (A,B,b) (x i) := by
    rw [rising_density ha hb (hx i).1.le ((hx i).2.trans h).le,
      rising_density hab (h.le.trans hb) (hx i).1.le (hx i).2.le]
    apply mul_lt_mul_of_pos_right _ (sub_pos.mpr (hx i).1)
    apply div_lt_div_of_pos_left (by norm_num)
    · exact mul_pos (sub_pos.mpr (ha.trans_le hb)) (sub_pos.mpr hab)
    · exact mul_lt_mul_of_pos_left (sub_lt_sub_right h A) (sub_pos.mpr (ha.trans_le hb))
  have hcmp : likelihood x (A,B,C)<likelihood x (A,B,b) := by
    unfold likelihood
    apply Finset.prod_lt_prod₀
    · intro i _
      rw [rising_density ha hb (hx i).1.le ((hx i).2.trans h).le]
      exact mul_pos (div_pos (by norm_num) (mul_pos (sub_pos.mpr (ha.trans_le hb))
        (sub_pos.mpr ha))) (sub_pos.mpr (hx i).1)
    · exact fun i _ ↦ (hstrict i).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,hstrict _⟩
  exact (not_lt_of_ge (hm hq)) hcmp

theorem right_two_bin_bound {n : ℕ} (x : Fin n → ℝ)
    {b B C : ℝ} (ht : C<b) (hU : b<B) (hx : ∀ i, x i<b) :
    (∑ i, if C<x i then (B-x i)⁻¹ else 0) ≤
      (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)/(B-b) +
      ((∑ i, if C<x i then (1:ℝ) else 0)-
       (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0))/(B-b+(b-C)/2) := by
  let f (i : Fin n) := if b-(b-C)/2<x i then (1:ℝ) else 0
  let g (i : Fin n) := if C<x i then (1:ℝ) else 0
  have he (i : Fin n) : (if C<x i then (B-x i)⁻¹ else 0) ≤
      f i/(B-b)+(g i-f i)/(B-b+(b-C)/2) := by
    have h0 : 0<B-b := sub_pos.mpr hU
    have h1 : 0<B-b+(b-C)/2 := by linarith
    dsimp [f,g]
    by_cases h : b-(b-C)/2<x i
    · have h' : C<x i := by linarith
      simp only [if_pos h,if_pos h',sub_self,zero_div,add_zero,one_div]
      exact (inv_le_inv₀ (by linarith [hx i]) h0).mpr (by linarith [hx i])
    · by_cases h' : C<x i
      · simp only [if_neg h,if_pos h',zero_div,sub_zero,zero_add,one_div]
        exact (inv_le_inv₀ (by linarith [hx i]) h1).mpr (by linarith [le_of_not_gt h])
      · simp [h,h']
  calc
    _ ≤ ∑ i, (f i/(B-b)+(g i-f i)/(B-b+(b-C)/2)) :=
      Finset.sum_le_sum fun i _ ↦ he i
    _ = _ := by rw [Finset.sum_add_distrib,← Finset.sum_div,← Finset.sum_div,Finset.sum_sub_distrib]

/-- Finite-sample deterministic tightness comparison for an interior fit. -/
theorem face_interior_mode_bound {n : ℕ} (hn : 0<n) {a b A B C : ℝ}
    (hab : a<b) (ha : A<C) (hb : C<B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<B ∧ x i<b) (hinj : Function.Injective x)
    (hm : IsMaxOn (likelihood x) domain (A,B,C))
    (hw1 : (99/100:ℝ)*(b-a)≤B-A) (hw2 : B-A≤(101/100:ℝ)*(b-a))
    (hk1 : (195/100:ℝ)*(n:ℝ)*(b-C)/(b-a)≤∑ i, if C<x i then (1:ℝ) else 0)
    (hk2 : (∑ i, if C<x i then (1:ℝ) else 0)≤(205/100:ℝ)*(n:ℝ)*(b-C)/(b-a))
    (hj1 : (975/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)≤
      ∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)
    (hj2 : (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)≤
      (1025/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)) :
    (n:ℝ)*(b-C)/(b-a)<100 := by
  by_contra! hlarge
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have ht : 0<b-C := by
    by_contra! h
    have h' := div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos hn'.le h)
      (sub_nonneg.mpr hab.le)
    linarith
  have hfeas (i : Fin n) : A<x i ∧ x i<B := ⟨(hx i).1,(hx i).2.1⟩
  have hbr := falling_count_bracket hn ha hb x hfeas hinj hm
  have hs := falling_score_zero ha hb x hfeas hm
  apply face_large_gap_contradiction
    (N := (n:ℝ)) (d := b-a) (W := B-A) (t := b-C) (U := B-b)
    (K := ∑ i, if C<x i then (1:ℝ) else 0)
    (J := ∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)
    (R := ∑ i, if C<x i then (B-x i)⁻¹ else 0)
    hn' (sub_pos.mpr hab) ht (sub_pos.mpr (ha.trans hb)) (by linarith)
    hw1 hw2 hlarge hk1 hk2 hj1 hj2
  · convert hbr using 1 <;> ring
  · convert hs using 1 <;> ring
  · intro hU
    exact right_two_bin_bound x (sub_pos.mp ht) (sub_pos.mp hU) (fun i ↦ (hx i).2.2)

theorem face_sample_no_ties {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) : ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω) := by
  let := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  let ν := law (a,b,b)
  let : NullSingletonClass ν := by unfold ν law; infer_instance
  have hD : MeasurableSet {z : ℝ × ℝ | z.1=z.2} :=
    measurableSet_eq_fun measurable_fst measurable_snd
  have hzero : (ν.prod ν) {z : ℝ × ℝ | z.1=z.2} = 0 := by
    rw [Measure.prod_apply hD]
    have he (x : ℝ) : Prod.mk x ⁻¹' {z : ℝ × ℝ | z.1=z.2} = {x} := by
      ext y
      simp [eq_comm]
    simp_rw [he,measure_singleton,lintegral_zero]
  have he (i j : ℕ) (hij : i ≠ j) : ∀ᵐ ω ∂P, s.obs i ω ≠ s.obs j ω := by
    have hl := (s.independent.indepFun hij).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hl
    rw [ae_iff]
    simp only [not_ne_iff] 
    change P ((fun ω ↦ (s.obs i ω,s.obs j ω)) ⁻¹' {z : ℝ × ℝ | z.1=z.2}) = 0
    rw [← Measure.map_apply_of_aemeasurable ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD,
      hl,hzero]
  have hall : ∀ᵐ ω ∂P, ∀ i j : ℕ, i ≠ j → s.obs i ω ≠ s.obs j ω := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    by_cases h : i=j
    · exact ae_of_all _ fun _ hn ↦ (hn h).elim
    · exact (he i j h).mono fun _ h' _ ↦ h'
  filter_upwards [hall] with ω hw i j hij
  by_contra hn
  exact hw i j hn hij

/-- All global fits have tight right endpoint and mode on the n scale. -/
theorem face_right_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) :
    BoundedInProbability P (fun n ω ↦
      ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let ε := 1/(100*d)
  have hε : 0<ε := by positivity
  let q : ℝ := 101/100
  have hq : 1<q := by norm_num [q]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  let F := (2/d/ε^2)*(1-q⁻¹)⁻¹
  have ht : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (F/M)) atTop (𝓝 0) := by
    have ht' := tendsto_inv_atTop_zero.const_mul F
    simpa [div_eq_mul_inv] using ENNReal.tendsto_ofReal ht'
  obtain ⟨M,hM,hMη⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη2))).exists
  let R := 2*M+100*d
  have hR : 0<R := by dsimp [R]; positivity
  have hMR : M≤R := by dsimp [R]; linarith
  let H := R+(101/100:ℝ)*d*((205/100:ℝ)*R/d+1)
  have hH : R≤H := by dsimp [H]; apply le_add_of_nonneg_right; positivity
  refine ⟨H,hR.le.trans hH,?_⟩
  have hc := face_global_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hbad := (hc (d/400) (by positivity)).eventually (Iio_mem_nhds hη2)
  have hnlarge : ∀ᶠ n : ℕ in atTop, R/(n:ℝ)≤d/100 := by
    have h := tendsto_natCast_atTop_atTop (R := ℝ)
    filter_upwards [h.eventually (eventually_ge_atTop (100*R/d)),eventually_gt_atTop (0:ℕ)] with n hn hn'
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
    apply (div_le_iff₀ hp).mpr
    have h' := (div_le_iff₀ hd).mp hn
    nlinarith only [h']
  filter_upwards [hbad,hnlarge,eventually_gt_atTop (0:ℕ),hm] with n hbad' hnR hn hfitn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let G : Set Ω := {ω | ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j}
  let Cbad : Set Ω := {ω | d/400 ≤ dist (m.estimate n ω) (a,b,b)}
  have hG : P Gᶜ < η/2 := by
    have hg := face_tail_grid hab s hn hM hε hq
    change P Gᶜ ≤ _ at hg
    refine hg.trans_lt ?_
    convert hMη using 1
    congr 1
    dsimp [F]
    ring
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  have hsub : {ω | H < ‖((n:ℝ)*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-b))‖} ≤ᵐ[P] Gᶜ ∪ Cbad := by
    filter_upwards [hfitn,hsupp,face_sample_no_ties hab s] with ω hfit hx hinj
    intro hω
    by_contra hnot
    have hgrid : ω∈G := by
      by_contra h; exact hnot (Or.inl h)
    have hdist : dist (m.estimate n ω) (a,b,b)<d/400 :=
      lt_of_not_ge (fun h ↦ hnot (Or.inr h))

    change H < ‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖ at hω
    generalize hqt : m.estimate n ω = z at hfit hdist hω
    rcases z with ⟨A,B,C⟩
    have hdom := hfit.1
    change A<B ∧ A≤C ∧ C≤B at hdom
    have hmax := hfit.2
    rw [dist_eq_norm,Prod.norm_def,Real.norm_eq_abs,Prod.norm_def,Real.norm_eq_abs,
      Real.norm_eq_abs] at hdist
    have hdistA : |A-a|<d/400 := (lt_of_le_of_lt (le_max_left _ _) hdist)
    have hdistB : |B-b|<d/400 := (lt_of_le_of_lt (le_max_left _ _) 
      (lt_of_le_of_lt (le_max_right _ _) hdist))
    have hdistC : |C-b|<d/400 := (lt_of_le_of_lt (le_max_right _ _) 
      (lt_of_le_of_lt (le_max_right _ _) hdist))
    have hA : A<C := by
      have h1 := (abs_lt.mp hdistA).2
      have h2 := (abs_lt.mp hdistC).1
      dsimp [d] at *
      linarith
    have hw1 : (99/100:ℝ)*d≤B-A := by
      have h1 := (abs_lt.mp hdistA).2
      have h2 := (abs_lt.mp hdistB).1
      dsimp [d] at *
      linarith
    have hw2 : B-A≤(101/100:ℝ)*d := by
      have h1 := (abs_lt.mp hdistA).1
      have h2 := (abs_lt.mp hdistB).2
      dsimp [d] at *
      linarith
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    have htpos (i : Fin n) : 0<density (a,b,b) (x i) :=
      domain_density_positive (q := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood x (A,B,C) :=
      (Finset.prod_pos fun i _ ↦ htpos i).trans_le
        (hmax (show (a,b,b)∈domain from ⟨hab,hab.le,le_rfl⟩))
    have hfeas := feasible_left_strict hA hdom.2.2 hpos
    have hC : C≤b := face_mode_le_truth hn hA hdom.2.2 x
      (fun i ↦ ⟨(hfeas i).1,(hx i).2⟩) hmax
    have hgrid' (j : ℕ) := hgrid j
    have hcount (t : ℝ) :
        countSet s (Ioi (b-t)) n ω = ∑ i : Fin n, if b-t<x i then (1:ℝ) else 0 := by
      unfold countSet
      rw [← Fin.sum_univ_eq_sum_range (fun i ↦ (Ioi (b-t)).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      simp [x,Set.indicator_apply]
    have hcap : (n:ℝ)*(b-C)≤R := by
      by_contra! hbig
      have ht : M/(n:ℝ)≤ (b-C)/2 := by
        apply (div_le_iff₀ hn').mpr
        dsimp [R] at hbig
        nlinarith only [hbig,mul_comm (n:ℝ) (b-C),hd]
      have ht' : M/(n:ℝ)≤ b-C := by linarith [div_pos hM hn']
      have htw : b-C≤d/100 := by linarith [(abs_lt.mp hdistC).1]
      rcases hdom.2.2.eq_or_lt with hbc | hbc
      · have hg := face_tail_grid_interpolate hab s hn ω hM hgrid' ht' htw
        have hz : countSet s (Ioi (b-(b-C))) n ω=0 := by
          rw [hcount,show b-(b-C)=C by ring]
          apply Finset.sum_eq_zero
          intro i _
          have hle : x i≤C := hbc ▸ (hfeas i).2
          simp [not_lt.mpr hle]
        rw [hz] at hg
        have hp : 0<(195/100:ℝ)*(n:ℝ)*(b-C)/(b-a) := by
          exact div_pos (mul_pos (mul_pos (by norm_num) hn') (by linarith [div_pos hM hn'])) hd
        linarith [hg.1]
      · have hfstrict (i : Fin n) : A<x i ∧ x i<B := by
          refine ⟨(hfeas i).1,lt_of_le_of_ne (hfeas i).2 ?_⟩
          intro he
          have hz : density (A,B,C) (x i) = 0 := by
            rw [he,density_right (p := (A,B,C)) hA hbc hbc.le le_rfl,sub_self,mul_zero]
          exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
        have h₁ := face_tail_grid_interpolate hab s hn ω hM hgrid' ht' htw
        have h₂ := face_tail_grid_interpolate hab s hn ω hM hgrid' ht (by linarith : (b-C)/2≤d/100)
        rw [hcount,show b-(b-C)=C by ring] at h₁
        rw [hcount] at h₂
        have h := face_interior_mode_bound hn hab hA hbc x
          (fun i ↦ ⟨(hfstrict i).1,(hfstrict i).2,(hx i).2⟩)
          (fun i j h ↦ Fin.ext (hinj h)) hmax hw1 hw2 h₁.1 h₁.2
          (by convert h₂.1 using 1 <;> ring) (by convert h₂.2 using 1 <;> ring)
        have hh : (100:ℝ)*d < (n:ℝ)*(b-C) := by
          dsimp [R] at hbig
          linarith
        exact (not_lt_of_ge (le_of_lt ((lt_div_iff₀ hd).mpr hh))) h
    have hCabs : |(n:ℝ)*(C-b)|≤R := by
      rw [abs_mul,abs_of_pos hn',abs_of_nonpos (sub_nonpos.mpr hC)]
      linarith [hcap]
    have hBC : (n:ℝ)*(B-C)≤(101/100:ℝ)*d*((205/100:ℝ)*R/d+1) := by
      rcases hdom.2.2.eq_or_lt with hbc | hbc
      · rw [← hbc,sub_self,mul_zero]
        positivity
      · have hfstrict (i : Fin n) : A<x i ∧ x i<B := by
          refine ⟨(hfeas i).1,lt_of_le_of_ne (hfeas i).2 ?_⟩
          intro he
          have hz : density (A,B,C) (x i) = 0 := by
            rw [he,density_right (p := (A,B,C)) hA hbc hbc.le le_rfl,sub_self,mul_zero]
          exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
        have hbr := falling_count_bracket hn hA hbc x hfstrict
          (fun i j h ↦ Fin.ext (hinj h)) hmax
        have hcnt := (face_tail_grid_interpolate hab s hn ω hM hgrid'
          (div_le_div_of_nonneg_right hMR hn'.le) hnR).2
        have htcap : b-C≤R/(n:ℝ) := (le_div_iff₀ hn').mpr (by rwa [mul_comm])
        have hmon := tail_count_mono s n ω b htcap
        have hh := hmon.trans hcnt
        dsimp only at hh
        rw [hcount,show b-(b-C)=C by ring] at hh
        rw [show (205/100:ℝ)*(n:ℝ)*(R/(n:ℝ))/(b-a)=(205/100:ℝ)*R/d by
          dsimp [d]; field_simp] at hh
        have h1 : (n:ℝ)*(B-C)/(B-A)≤(205/100:ℝ)*R/d+1 := by 
          linarith [(abs_le.mp hbr).1,hh]
        have h2 := (div_le_iff₀ (sub_pos.mpr hdom.1)).mp h1
        exact h2.trans (by
          apply (mul_le_mul_of_nonneg_left hw2 (by positivity :
            0≤(205/100:ℝ)*R/d+1)).trans_eq
          ring)
    have hBabs : |(n:ℝ)*(B-b)|≤H := by
      rw [show (n:ℝ)*(B-b)=(n:ℝ)*(B-C)+(n:ℝ)*(C-b) by ring]
      apply (abs_add_le _ _).trans
      rw [abs_of_nonneg (mul_nonneg hn'.le (sub_nonneg.mpr hdom.2.2))]
      dsimp [H]
      linarith
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hω
    exact (not_lt_of_ge (max_le hBabs (hCabs.trans hH))) hω

  have hcb : P Cbad < η/2 := hbad'
  calc
    _ ≤ P (Gᶜ ∪ Cbad) := measure_mono_ae hsub
    _ ≤ P Gᶜ+P Cbad := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hG hcb
    _ = η := ENNReal.add_halves η

theorem face_leftRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ p.2.2≤p.2.1)
    (hq : δ≤q.2.2-q.1 ∧ q.2.2≤q.2.1) (x : ℝ) :
    |leftRem q x-leftRem p x| ≤ 2*totalError q p/δ^2 := by
  rw [leftRem_max,leftRem_max]
  have h1 := inv_lipschitz hδ (show δ≤q.2.1-q.1 by linarith [hq.1,hq.2])
    (show δ≤p.2.1-p.1 by linarith [hp.1,hp.2])
  have h2 := inv_lipschitz hδ (show δ≤max x q.2.2-q.1 by linarith [hq.1,le_max_right x q.2.2])
    (show δ≤max x p.2.2-p.1 by linarith [hp.1,le_max_right x p.2.2])
  have hb : |(q.2.1-q.1)-(p.2.1-p.1)| ≤ totalError q p := by
    rw [show (q.2.1-q.1)-(p.2.1-p.1)=(q.2.1-p.2.1)-(q.1-p.1) by ring]
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.2.2-p.2.2)])
  have hc : |(max x q.2.2-q.1)-(max x p.2.2-p.1)| ≤ totalError q p := by
    rw [show (max x q.2.2-q.1)-(max x p.2.2-p.1)=
      (max x q.2.2-max x p.2.2)-(q.1-p.1) by ring]
    have h := abs_max_sub_max_le_max x q.2.2 x p.2.2
    rw [sub_self,abs_zero,show max (0:ℝ) |q.2.2-p.2.2|=|q.2.2-p.2.2| from max_eq_right (abs_nonneg _)] at h
    exact (abs_sub _ _).trans (by unfold totalError; linarith [abs_nonneg (q.2.1-p.2.1)])
  have h1' := h1.trans (div_le_div_of_nonneg_right hb (sq_nonneg δ))
  have h2' := h2.trans (div_le_div_of_nonneg_right hc (sq_nonneg δ))
  rw [show (q.2.1-q.1)⁻¹+(max x q.2.2-q.1)⁻¹-
      ((p.2.1-p.1)⁻¹+(max x p.2.2-p.1)⁻¹)=
      ((q.2.1-q.1)⁻¹-(p.2.1-p.1)⁻¹)+
        ((max x q.2.2-q.1)⁻¹-(max x p.2.2-p.1)⁻¹) by ring]
  exact (abs_add_le _ _).trans ((add_le_add h1' h2').trans_eq (by ring))

theorem face_rem_sum_bound {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ p.2.2≤p.2.1)
    (hq : δ≤q.2.2-q.1 ∧ q.2.2≤q.2.1) (n : ℕ) (x : ℕ → ℝ) :
    |(∑ i ∈ Finset.range n,leftRem q (x i))-(∑ i ∈ Finset.range n,leftRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2) := by
  rw [← Finset.sum_sub_distrib]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  have h := Finset.sum_le_sum (fun i (_ : i∈Finset.range n) ↦ face_leftRem_lipschitz hδ hp hq (x i))
  simpa using h

theorem face_left_fit_equation {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    {n : ℕ} (hm : ∀ᵐ ω ∂P, m.estimate n ω∈domain ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain (m.estimate n ω)) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 → q.2.2≤q.2.1 ∧
      (∀ i∈Finset.range n,a<s.obs i ω ∧ s.obs i ω<b ∧ q.1<s.obs i ω) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        ∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹ := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hm,hsupp] with ω hf hx
  let q := m.estimate n ω
  dsimp only
  intro hq
  have hd := hf.1.2.2
  have ht : 0<likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) := by
    unfold likelihood
    exact Finset.prod_pos fun i _ ↦ domain_density_positive (q := (a,b,b))
      ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
  have hpos : 0<likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    ht.trans_le (hf.2 (show (a,b,b)∈domain from ⟨hab,hab.le,le_rfl⟩))
  have hfeas := feasible_left_strict hq hd hpos
  have hh := lower_score_zero hq hd (fun i : Fin n ↦ s.obs i ω) hpos hf.2
  change (∑ i : Fin n,leftRem q (s.obs i ω)) = ∑ i : Fin n,(s.obs i ω-q.1)⁻¹ at hh
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ leftRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω-q.1)⁻¹)] at hh
  exact ⟨hd,fun i hi ↦ ⟨(hx i).1,(hx i).2,(hfeas ⟨i,Finset.mem_range.mp hi⟩).1⟩,hh⟩

theorem face_truth_rem_sum {a b : ℝ} (x : ℕ → ℝ) (n : ℕ)
    (hx : ∀ i∈Finset.range n,x i≤b) :
    (∑ i ∈ Finset.range n,leftRem (a,b,b) (x i))=(n:ℝ)*2/(b-a) := by
  have he (i : ℕ) (hi : i∈Finset.range n) : leftRem (a,b,b) (x i)=2/(b-a) := by
    rw [leftRem_max,max_eq_right (hx i hi)]
    change (b-a)⁻¹+(b-a)⁻¹=2/(b-a)
    ring
  rw [Finset.sum_congr rfl he,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  ring

theorem face_score_exact {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (ω : Ω) :
    Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0 =
      ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a))/rate n := by
  unfold Edge.score
  have h := collision_right_inverse_mean (a := 0) (b := b-a) (sub_pos.mpr hab)
  simp only [sub_zero] at h
  rw [h]
  simp only [sub_zero,show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,← Finset.mul_sum,
    div_eq_mul_inv]
  ring

/-- The lower endpoint is tight on the critical scale, after the right
localization.  Fixed-cutoff curvature absorbs the smooth score drift. -/
theorem face_left_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    BoundedInProbability P (fun n ω ↦ rate n*((m.estimate n ω).1-a)) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let κ := 1/d^2
  have hκ : 0<κ := by positivity
  let δ := d/4
  have hδ : 0<δ := by positivity
  let J := 2/δ^2+1
  have hJ : 0<J := by positivity
  let r := rate
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  obtain ⟨δa,hδa,hfixed⟩ := fixed_curvature_cutoff (collision_right_edge hd)
    (collision_right_edgeDensity hd) (leftSample s) J hJ
  let ρ := min δ δa
  have hρ : 0<ρ := lt_min hδ hδa
  have hρδ := min_le_left δ δa
  have hρa := min_le_right δ δa
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  have hS : BoundedInProbability P S := boundedInProbability_of_limit (collision_right_critical_score hab s 0)
  have hRight := face_right_tight hab s m hm
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨V,hV,hVT⟩ := hS ((η/2)/2) hη4
  obtain ⟨U,hU,hUT⟩ := hRight ((η/2)/2) hη4
  let K := (V+4*U/δ^2+1)/(κ/8)
  have hK : 0<K := by positivity
  refine ⟨K,hK.le,?_⟩
  let Near n := {ω | ρ≤dist (m.estimate n ω) (a,b,b)}
  let Fixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δa (s.obs i ω-a))^2)<4*J*(n:ℝ)}
  let Crit n := {ω | (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2}
  let Clear n := {ω | ∃ i : Fin n,s.obs i ω-a≤K/r n}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp (face_global_consistency hab s m hm)) ρ hρ
  have hnFixed : Tendsto (fun n ↦ P (Fixed n)) atTop (𝓝 0) := hfixed
  have hnCrit : Tendsto (fun n ↦ P (Crit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (collision_right_square_lln hab s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  have hnClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance (collision_right_edge hd) (leftSample s) K hK)
  let Bad n := Near n ∪ (Fixed n ∪ (Crit n ∪ Clear n))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnFixed (vanishing_union hnCrit hnClear))
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_ge_atTop (2:ℕ),hVT,hUT,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (max 1 (8*J/κ))),hm] with n hn hVtail hUtail hbad hlogn hfitn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn'.le (by linarith))
  have hr1 : 1≤r n := by
    have hnn : (1:ℝ)≤(n:ℝ) := by exact_mod_cast (show 1≤n by omega)
    nlinarith [mul_le_mul hnn hlog1.le (by norm_num : 0≤(1:ℝ)) hn'.le]
  let Sbad := {ω | V<‖S n ω‖}
  let Ubad := {ω | U<‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | K<‖r n*((m.estimate n ω).1-a)‖} ≤ᵐ[P] (Sbad∪Ubad)∪Bad n := by
    filter_upwards [face_left_fit_equation hab s m hfitn] with ω hEq
    intro hfail
    by_contra hnot
    have hnS : ω∉Sbad ∧ ω∉Ubad ∧ ω∉Bad n := by simpa only [mem_union,not_or,and_assoc] using hnot
    have hgood : ω∉Near n ∧ ω∉Fixed n ∧ ω∉Crit n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or] using hnS.2.2
    let q := m.estimate n ω
    have hnear : dist q (a,b,b)<ρ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<ρ ∧ |q.2.1-b|<ρ ∧ |q.2.2-b|<ρ at hnear
    have hna := abs_lt.mp hnear.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap : δ≤q.2.2-q.1 := by dsimp [δ,d] at *; linarith
    have hq : q.1<q.2.2 := sub_pos.mp (hδ.trans_le hgap)
    have heq := hEq hq
    have hright : |(n:ℝ)*(q.2.1-b)|≤U ∧ |(n:ℝ)*(q.2.2-b)|≤U := by
      have hh : ‖((n:ℝ)*(q.2.1-b),(n:ℝ)*(q.2.2-b))‖≤U := le_of_not_gt hnS.2.1
      simpa only [Prod.norm_def,Real.norm_eq_abs,max_le_iff] using hh
    have htot : (n:ℝ)*totalError q (a,b,b)≤(n:ℝ)*|q.1-a|+2*U := by
      simp only [abs_mul,abs_of_pos hn'] at hright
      change (n:ℝ)*(|q.1-a|+|q.2.1-b|+|q.2.2-b|)≤_ 
      rw [mul_add,mul_add]
      linarith [hright.1,hright.2]
    have hrem := face_rem_sum_bound hδ (p := (a,b,b)) (q := q)
      ⟨by dsimp [δ,d]; linarith,le_rfl⟩ ⟨hgap,heq.1⟩ n (fun i ↦ s.obs i ω)
    rw [heq.2.2,face_truth_rem_sum _ _ (fun i hi ↦ (heq.2.1 i hi).2.1.le)] at hrem
    have hrem' : |(∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a)|≤
      J*(n:ℝ)*|q.1-a|+4*U/δ^2 := by
      apply hrem.trans
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hJ' : 2/δ^2≤J := by dsimp [J]; linarith
      have hhh := mul_le_mul_of_nonneg_right hJ' (mul_nonneg hn'.le (abs_nonneg (q.1-a)))
      ring_nf at hh hhh ⊢
      linarith only [hh,hhh]
    have hscore : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a)|≤V*r n := by
      have hh : |S n ω|≤V := le_of_not_gt hnS.1
      rw [show S n ω= _ from face_score_exact hab s n ω,abs_div,abs_of_pos hr] at hh
      exact (div_le_iff₀ hr).mp hh
    have hUpper : |(∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)|≤
        J*(n:ℝ)*|q.1-a|+4*U/δ^2+V*r n := by
      have hh := abs_sub ((∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a))
        ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a))
      rw [show ((∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a))-((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a)) = (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹) by ring] at hh
      exact hh.trans (add_le_add hrem' hscore)
    have hJcrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤κ/2*(r n)^2 := by
      rw [hr2]
      have h := (div_lt_iff₀ hκ).mp ((le_max_right 1 (8*J/κ)).trans_lt hlogn)
      have h' := mul_le_mul_of_nonneg_right h.le hn'.le
      change 8*J*(n:ℝ) ≤ Real.log (n:ℝ)*κ*(n:ℝ) at h'
      nlinarith only [h']
    have hCrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.1))
    have hLower := two_scale_inverse_change (d := fun i ↦ s.obs i ω-a) (z := a-q.1)
      (fun i hi ↦ sub_pos.mpr (heq.2.1 i hi).1)
      (fun i hi ↦ by linarith [(heq.2.1 i hi).2.2])
      hδa hJ.le (show 0≤(κ/8)*(r n)^2 by positivity) (div_pos hK hr)
      (by rw [abs_sub_comm]; exact hnear.1.le.trans hρa)
      (fun i hi ↦ (lt_of_not_ge (fun hh ↦ hgood.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)).le)
      (le_of_not_gt hgood.2.1) hCrit
    have he : (fun i ↦ (s.obs i ω-a+(a-q.1))⁻¹)=(fun i ↦ (s.obs i ω-q.1)⁻¹) := by
      funext i; congr 1; ring
    rw [he,abs_sub_comm a q.1] at hLower
    have hmin := hLower.trans hUpper
    have hfail' : K/r n < |q.1-a| := by
      apply (div_lt_iff₀ hr).mpr
      simpa [Real.norm_eq_abs,abs_mul,abs_of_pos hr,mul_comm] using hfail
    rw [min_eq_right hfail'.le] at hmin
    have hsmall : (κ/8)*(r n)^2*(K/r n)=(κ/8)*K*r n := by field_simp
    rw [hsmall] at hmin
    have hK' : (κ/8)*K=V+4*U/δ^2+1 := by dsimp [K]; field_simp
    rw [hK'] at hmin
    have hmult := mul_le_mul_of_nonneg_left hr1 (show 0≤4*U/δ^2 by positivity)
    nlinarith only [hmin,hmult,hr]
  have hSU : P (Sbad∪Ubad)<η/2 := by
    refine (measure_union_le _ _).trans_lt ?_
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hVtail hUtail
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hSU hbad

/-- Critical inverse-score linearization for every global maximizer on the
full right-face fit domain. The remaining two coordinates have already
been localized, so no root-n mode assumption is needed. -/
theorem face_left_linearization {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ rate n*((m.estimate n ω).1-a) +
      (b-a)^2 * Edge.score (law (0,b-a,b-a)) 2 (rate n) n
        (fun i ↦ s.obs i ω-a) 0) atTop (fun _ ↦ 0) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let κ := 1/d^2
  have hκ : 0<κ := by positivity
  let δ := d/4
  have hδ : 0<δ := by positivity
  let r := rate
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  have hleft := face_left_tight hab s m hm
  have hright := face_right_tight hab s m hm
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨K0,hK0,hKT⟩ := hleft ((η/2)/2) hη4
  obtain ⟨U,hU,hUT⟩ := hright ((η/2)/2) hη4
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let D := K*(2*(κ+1)+1)+1
  have hD : 0<D := by positivity
  let t := min (1/2) (ε*κ/(2*D))
  have ht : 0<t := by positivity
  have ht2 : t≤1/2 := min_le_left _ _
  have htD : t*D≤ε*κ/2 := by
    have h := (le_div_iff₀ (show 0<2*D by positivity)).mp
      (min_le_right (1/2:ℝ) (ε*κ/(2*D)))
    linarith only [h]
  let Near n := {ω | δ≤dist (m.estimate n ω) (a,b,b)}
  let Crit n := {ω | t≤|(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ|}
  let Clear n := {ω | ∃ i : Fin n,s.obs i ω-a≤(K/t)/r n}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp (face_global_consistency hab s m hm)) δ hδ
  have hnCrit : Tendsto (fun n ↦ P (Crit n)) atTop (𝓝 0) := by
    simpa only [Crit,r,rate,κ,d,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (collision_right_square_lln hab s) t ht)
  have hnClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance (collision_right_edge hd)
      (leftSample s) (K/t) (div_pos hK ht))
  let Bad n := Near n ∪ (Crit n ∪ Clear n)
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnCrit hnClear)
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hrinf : Tendsto r atTop atTop := criticalRate_atTop
  have hratio : Tendsto (fun n : ℕ ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0) := by
    apply hlog.inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ),hlog.eventually (eventually_gt_atTop (1:ℝ))] with n hn hl
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    change 1 < Real.log (n:ℝ) at hl
    have hl' : 0<Real.log (n:ℝ) := by linarith
    rw [show (r n)^2=(n:ℝ)*Real.log n from Real.sq_sqrt (mul_nonneg hn'.le hl'.le)]
    change (Real.log (n:ℝ))⁻¹ = _
    field_simp
  have hsmall : Tendsto (fun n : ℕ ↦ (2/δ^2)*(K*((n:ℝ)/(r n)^2)+2*U/(r n))) atTop (𝓝 0) := by
    have h := ((hratio.const_mul K).add (hrinf.inv_tendsto_atTop.const_mul (2*U))).const_mul (2/δ^2)
    simpa [div_eq_mul_inv] using h
  filter_upwards [eventually_ge_atTop (2:ℕ),hKT,hUT,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),hsmall.eventually (Iio_mem_nhds ht),hm] with n hn hkt hut hbad hlogn hs hfitn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  change 1 < Real.log (n:ℝ) at hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  let Lbad := {ω | K0<‖r n*((m.estimate n ω).1-a)‖}
  let Rbad := {ω | U<‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | ε≤‖r n*((m.estimate n ω).1-a)+d^2*S n ω-0‖} ≤ᵐ[P]
      (Lbad∪Rbad)∪ Bad n := by
    filter_upwards [face_left_fit_equation hab s m hfitn] with ω heq
    intro hfail
    by_contra hnot
    have hg : ω∉Lbad ∧ ω∉Rbad ∧ ω∉Near n ∧ ω∉Crit n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or,and_assoc] using hnot
    let q := m.estimate n ω
    have hnear : dist q (a,b,b)<δ := lt_of_not_ge hg.2.2.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<δ ∧ |q.2.1-b|<δ ∧ |q.2.2-b|<δ at hnear
    have hgap : δ≤q.2.2-q.1 := by
      have h1 := (abs_lt.mp hnear.1).2
      have h2 := (abs_lt.mp hnear.2.2).1
      dsimp [δ,d] at *
      linarith
    have hfit := heq (sub_pos.mp (hδ.trans_le hgap))
    have hL : |q.1-a|≤K/r n := by
      have hh : |r n*(q.1-a)|≤K0 := le_of_not_gt hg.1
      rw [abs_mul,abs_of_pos hr] at hh
      apply (le_div_iff₀ hr).mpr
      dsimp [K]
      linarith [mul_comm (r n) |q.1-a|]
    have hR : |q.2.1-b|≤U/(n:ℝ) ∧ |q.2.2-b|≤U/(n:ℝ) := by
      have hh : ‖((n:ℝ)*(q.2.1-b),(n:ℝ)*(q.2.2-b))‖≤U := le_of_not_gt hg.2.1
      rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff,abs_mul,abs_mul,abs_of_pos hn'] at hh
      exact ⟨(le_div_iff₀ hn').mpr (by linarith [hh.1,mul_comm (n:ℝ) |q.2.1-b|]),
        (le_div_iff₀ hn').mpr (by linarith [hh.2,mul_comm (n:ℝ) |q.2.2-b|])⟩
    have htot : totalError q (a,b,b)≤K/r n+2*U/(n:ℝ) := by
      change |q.1-a|+|q.2.1-b|+|q.2.2-b|≤_
      rw [show 2*U/(n:ℝ)=2*(U/(n:ℝ)) by ring]
      linarith [hL,hR.1,hR.2]
    have hrem := face_rem_sum_bound hδ (p := (a,b,b)) (q := q)
      ⟨by dsimp [δ,d]; linarith,le_rfl⟩ ⟨hgap,hfit.1⟩ n (fun i ↦ s.obs i ω)
    rw [face_truth_rem_sum _ _ (fun i hi ↦ (hfit.2.1 i hi).2.1.le)] at hrem
    have hrem' : |(∑ i ∈ Finset.range n,leftRem q (s.obs i ω))-(n:ℝ)*2/(b-a)|/r n≤t := by
      apply (div_le_div_of_nonneg_right hrem hr.le).trans
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hh' := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hn'.le) hr.le
      apply hh'.trans
      rw [show (n:ℝ)*(2*(K/r n+2*U/(n:ℝ))/δ^2)/r n =
        (2/δ^2)*(K*((n:ℝ)/(r n)^2)+2*U/(r n)) by field_simp]
      exact hs.le
    have hcrit : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ|≤t :=
      (lt_of_not_ge hg.2.2.2.1).le
    have hclear (i : ℕ) (hi : i∈Finset.range n) : |a-q.1|≤t*(s.obs i ω-a) := by
      have hh : (K/t)/r n < s.obs i ω-a :=
        lt_of_not_ge (fun h ↦ hg.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      have hhh := (div_lt_iff₀ ht).mp (show K/r n/t < s.obs i ω-a by rwa [div_right_comm])
      rw [abs_sub_comm]
      linarith
    have hdpos (i : ℕ) (hi : i∈Finset.range n) : 0<s.obs i ω-a := sub_pos.mpr (hfit.2.1 i hi).1
    have hzpos (i : ℕ) (hi : i∈Finset.range n) : 0<s.obs i ω-a+(a-q.1) := by
      linarith [(hfit.2.1 i hi).2.2]
    have hsec := secant_square_bound hr ht.le ht2 hdpos hclear
    have hcurv : |(∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-κ|
        ≤ t*(2*(κ+1)+1) := by
      have hh := abs_sub ((∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2)
        (κ-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2)
      rw [sub_sub_sub_cancel_right,abs_sub_comm κ] at hh
      have hs' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2≤κ+1 by
        linarith [(abs_le.mp hcrit).2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hsec,hcrit,hs']
    have hfit' : (∑ i ∈ Finset.range n,leftRem q (s.obs i ω))=
        ∑ i ∈ Finset.range n,(s.obs i ω-a+(a-q.1))⁻¹ := by
      rw [hfit.2.2]
      apply Finset.sum_congr rfl
      intro i _
      congr 1
      ring
    have hlin := inverse_linearization_point (d := fun i ↦ s.obs i ω-a) (z := a-q.1)
      (k := κ) (S := S n ω) (R0 := (n:ℝ)*2/(b-a)) hr hκ hdpos hzpos hfit'
    have hzero : ((n:ℝ)*2/(b-a)-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n+S n ω=0 := by
      rw [show S n ω=_ from face_score_exact hab s n ω]
      ring
    rw [hzero,abs_zero,add_zero] at hlin
    have hbound : |r n*(a-q.1)|≤K := by
      rw [abs_mul,abs_of_pos hr,abs_sub_comm]
      have hh := (le_div_iff₀ hr).mp hL
      linarith [mul_comm (r n) |q.1-a|]
    have h' := mul_le_mul hbound hcurv (abs_nonneg _) hK.le
    have hfinal : |r n*(a-q.1)-S n ω/κ|≤ε/2 := by
      apply hlin.trans
      apply (div_le_iff₀ hκ).mpr
      dsimp [D] at htD
      nlinarith only [h',hrem',htD]
    have he : r n*(q.1-a)+d^2*S n ω= -(r n*(a-q.1)-S n ω/κ) := by
      dsimp [κ]
      simp [div_eq_mul_inv]
      ring
    change ε≤‖r n*(q.1-a)+d^2*S n ω-0‖ at hfail
    rw [sub_zero,Real.norm_eq_abs,he,abs_neg] at hfail
    linarith
  have hLR : P (Lbad∪Rbad)<η/2 := by
    refine (measure_union_le _ _).trans_lt ?_
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hkt hut
  apply le_of_lt
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hLR hbad

theorem face_left_global_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).1-a)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal) := by
  have hscore := collision_right_critical_score hab s 0
  rw [mul_zero] at hscore
  have h := scale_normal_inverse (sq_pos_of_pos (sub_pos.mpr hab)) hscore
    (-(b-a)^2) (by ring)
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm' := m.measurable_estimate n
    fun_prop
  · convert face_left_linearization hab s m hm using 1
    funext n ω
    unfold rate
    ring

end Asymptotics.Endpoint.Triang

end
