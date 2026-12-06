module

public import Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Families.BetaBinomialPoissonEffective
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2BBinomNormalizer
open Disc2BBinomWeightTaylor
open Disc2BBinomPoissonExpansion (X Y)
open BetaBinomialPoissonEffective

noncomputable def D (B : ℝ) := 40*8^3*(B+1)^6
noncomputable def T (B : ℝ) (k : ℕ) := D B*((k:ℝ)+1)^7
noncomputable def geom (B : ℝ) (J k : ℕ) := (2*(1+4*B))^J*(1/2:ℝ)^k
noncomputable def envelope (B : ℝ) (J k : ℕ) := 5*geom B J k*(T B k)^3

theorem D_one {B : ℝ} (hB : 0<B) : 1≤D B := by
  unfold D
  have H : 1≤(B+1)^6 := one_le_pow₀ (by linarith)
  nlinarith

theorem T_one {B : ℝ} (hB : 0<B) (k : ℕ) : 1≤T B k := by
  unfold T
  exact one_le_mul_of_one_le_of_one_le (D_one hB) (one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k]))

theorem sum_C_le {B : ℝ} (hB : 0<B) (k : ℕ) :
    (∑ j∈Finset.range k,C B j)≤T B k := by
  have h (j : ℕ) : C B j=D B*((j:ℝ)+1)^6 := by unfold C D H; ring
  simp_rw [h]
  calc
    _≤∑ _j∈Finset.range k,D B*((k:ℝ)+1)^6 := by
      apply Finset.sum_le_sum
      intro j hj
      have H : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
      gcongr <;> unfold D <;> positivity
    _= (k:ℝ)*D B*((k:ℝ)+1)^6 := by simp <;> ring
    _≤_ := by
      unfold T
      rw [pow_succ]
      have H := mul_le_mul_of_nonneg_left (show (k:ℝ)≤k+1 by linarith) (show 0≤D B*((k:ℝ)+1)^6 by unfold D; positivity)
      linarith only [H]

theorem geom_summable (B : ℝ) (J p : ℕ) :
    Summable (fun k : ℕ ↦ geom B J k*((k:ℝ)+1)^p) := by
  have H := summable_pow_mul_geometric_of_norm_lt_one (R:=ℝ) p
    (show ‖(1/2:ℝ)‖<1 by norm_num)
  have H' := (summable_nat_add_iff 1).2 H
  have H'' := H'.mul_left (2*(2*(1+4*B))^J)
  convert H'' using 1
  funext k
  unfold geom
  push_cast
  rw [pow_succ (1/2:ℝ)]
  ring

theorem envelope_summable (B : ℝ) (J : ℕ) : Summable (envelope B J) := by
  have H := (geom_summable B J 21).mul_left (5*(D B)^3)
  convert H using 1
  funext k
  unfold envelope T
  ring

theorem envelope_nonneg {B : ℝ} (hB : 0<B) (J k : ℕ) : 0≤envelope B J k := by unfold envelope geom T D; positivity

theorem base_le_geom {B m : ℝ} (hm : 0<m) (hmB : m≤B) (J : ℕ)
    (hB' : ∀ j : ℕ,m/((j:ℝ)+1)≤majorant B J j) (k : ℕ) :
    base m k≤geom B J k := by
  rw [← base_prod]
  calc
    p0 (fun j : ℕ ↦ m/((j:ℝ)+1)) k≤p0 (majorant B J) k := by
      unfold p0
      gcongr with j hj
      exact hB' j
    _≤_ := majorant_prod (hm.trans_le hmB) J k

theorem UV_bound {B m d s r : ℝ} (hm : 0<m) (hB : m≤B) (hr : 0≤r)
    (hd : |d|≤r) (hs : |s|≤r) (k : ℕ) :
    |U m d s k|≤r*T B k ∧ |V m d s k|≤r^2*(T B k)^2 := by
  have hB0 := hm.trans_le hB
  have hH (j : ℕ) (hj : j∈Finset.range k) : H B j≤D B*((k:ℝ)+1)^6 := by
    have hH1 := H_one hB0 j
    have hH2 : H B j≤C B j := by unfold C; nlinarith [mul_nonneg (sq_nonneg (H B j)) (sub_nonneg.mpr hH1),mul_nonneg (show 0≤H B j by linarith) (sub_nonneg.mpr hH1)]
    have hC : C B j=D B*((j:ℝ)+1)^6 := by unfold C D H; ring
    rw [hC] at hH2
    have hj' : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
    exact hH2.trans (by gcongr; unfold D; positivity)
  let A := D B*((k:ℝ)+1)^6
  have hA : 0≤A := by unfold A D; positivity
  have hXY (j : ℕ) (hj : j∈Finset.range k) : |X m d s j|+|Y m d s j|≤A*r :=
    (XY_bound hm hB hr hd hs j).trans (mul_le_mul_of_nonneg_right (hH j hj) hr)
  constructor
  · unfold U
    calc
      _≤∑ j∈Finset.range k,|X m d s j-Y m d s j| := Finset.abs_sum_le_sum_abs _ _
      _≤∑ _j∈Finset.range k,A*r := Finset.sum_le_sum fun j hj ↦ (abs_sub _ _).trans (hXY j hj)
      _=(k:ℝ)*A*r := by simp <;> ring
      _≤r*T B k := by unfold T A; rw [pow_succ]; nlinarith [mul_nonneg (mul_nonneg hA hr) (show 0≤(k:ℝ)+1-k by linarith)]
  · unfold V
    calc
      _≤∑ j∈Finset.range k,|-(X m d s j)^2/2+(Y m d s j)^2/2| := Finset.abs_sum_le_sum_abs _ _
      _≤∑ _j∈Finset.range k,(A*r)^2 := by
        apply Finset.sum_le_sum
        intro j hj
        have h := hXY j hj
        have hx : |X m d s j|≤A*r := by linarith [abs_nonneg (Y m d s j)]
        have hy : |Y m d s j|≤A*r := by linarith [abs_nonneg (X m d s j)]
        have H := (abs_add_le (-(X m d s j)^2/2) ((Y m d s j)^2/2))
        simp only [abs_div,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<2),abs_pow,sq_abs] at H
        have Hx := pow_le_pow_left₀ (abs_nonneg _) hx 2
        have Hy := pow_le_pow_left₀ (abs_nonneg _) hy 2
        rw [sq_abs] at Hx Hy
        linarith only [H,Hx,Hy]
      _=(k:ℝ)*(A*r)^2 := by simp <;> ring
      _≤r^2*(T B k)^2 := by
        have hkk : (k:ℝ)≤((k:ℝ)+1)^2 := by nlinarith [Nat.cast_nonneg (α:=ℝ) k,sq_nonneg (k:ℝ)]
        have H := mul_le_mul_of_nonneg_right hkk (sq_nonneg (A*r))
        unfold T A
        rw [pow_succ]
        convert H using 1 <;> ring

noncomputable def Z (m d s : ℝ) := ∑' k,cut m d s k
noncomputable def Amean (m d s : ℝ) := ∑' k,base m k*U m d s k/exp m
noncomputable def Bmean (m d s : ℝ) := ∑' k,base m k*((U m d s k)^2/2+V m d s k)/exp m

theorem base_sum {m : ℝ} (hm : 0<m) : HasSum (base m) (exp m) := by
  have H := (hasSum_one_poissonMeasure m.toNNReal).mul_left (exp m)
  convert H using 1
  · funext k
    unfold base
    rw [Real.coe_toNNReal _ hm.le,← mul_div_assoc,← mul_assoc,← exp_add,add_neg_cancel,exp_zero,one_mul]
  · ring


/-- Uniform partition expansion in the cancelling effective coordinates.
The normalizer error is cubic in |dispersion|+product, not in the
individual inverse labels. -/
theorem partition_expansion {B : ℝ} (hB : 0<B) (J : ℕ) :
    ∃ C₀≥0,∀ m d s r : ℝ,0<m → m≤B → 0≤r → r≤1 → |d|≤r → |s|≤r →
      (∀ j : ℕ,m/((j:ℝ)+1)*clamp (X m d s j) (Y m d s j)≤majorant B J j) →
      (∀ j : ℕ,m/((j:ℝ)+1)≤majorant B J j) →
      |Z m d s/exp m-1-Amean m d s-Bmean m d s|≤C₀*r^3 ∧
      |Amean m d s|≤C₀*r ∧ |Bmean m d s|≤C₀*r^2 := by
  let E := envelope B J
  let C₀ := ∑' k,E k
  have hE := envelope_summable B J
  have hE0 k := envelope_nonneg hB J k
  have hC₀ : 0≤C₀ := tsum_nonneg hE0
  refine ⟨C₀,hC₀,?_⟩
  intro m d s r hm hmB hr hr1 hd hs hA hbase
  have hbase0 k : 0≤base m k := by unfold base; positivity
  have hgeom k : base m k≤geom B J k := base_le_geom hm hmB J hbase k
  have hT k := T_one hB k
  have hpoly (k : ℕ) : |cut m d s k-base m k*(1+U m d s k+(U m d s k)^2/2+V m d s k)|≤r^3*E k := by
    refine (cut_remainder hm hmB hr hr1 hd hs J hA hbase k).trans ?_
    let S := ∑ j∈Finset.range k,C B j
    have hS : 0≤S := Finset.sum_nonneg fun j _ ↦ by unfold C H; positivity
    have hS' : S≤T B k := sum_C_le hB k
    have h1 : S+3*S^2+S^3≤T B k+3*(T B k)^2+(T B k)^3 := by gcongr
    have h2 : T B k+3*(T B k)^2+(T B k)^3≤5*(T B k)^3 := by
      nlinarith [mul_nonneg (sq_nonneg (T B k)) (sub_nonneg.mpr (hT k)),mul_nonneg (show 0≤T B k by linarith [hT k]) (sub_nonneg.mpr (hT k))]
    unfold E envelope geom
    have H := mul_le_mul_of_nonneg_left (h1.trans h2) (show 0≤r^3*((2*(1+4*B))^J*(1/2:ℝ)^k) by positivity)
    convert H using 1 <;> ring
  have hU (k : ℕ) : |base m k*U m d s k|≤r*E k := by
    rw [abs_mul,abs_of_nonneg (hbase0 k)]
    have H := mul_le_mul (hgeom k) (UV_bound hm hmB hr hd hs k).1 (abs_nonneg _) (hbase0 k |>.trans (hgeom k))
    have hT' : T B k≤5*(T B k)^3 := by nlinarith [mul_nonneg (sq_nonneg (T B k)) (sub_nonneg.mpr (hT k)),mul_nonneg (show 0≤T B k by linarith [hT k]) (sub_nonneg.mpr (hT k))]
    unfold E envelope
    exact H.trans (by
      have H' := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hT' hr) (hbase0 k |>.trans (hgeom k))
      convert H' using 1 <;> ring)
  have hV (k : ℕ) : |base m k*((U m d s k)^2/2+V m d s k)|≤r^2*E k := by
    rw [abs_mul,abs_of_nonneg (hbase0 k)]
    have HU := UV_bound hm hmB hr hd hs k
    have H0 := pow_le_pow_left₀ (abs_nonneg _) HU.1 2
    rw [sq_abs,mul_pow] at H0
    have H1 : |(U m d s k)^2/2+V m d s k|≤2*r^2*(T B k)^2 := by
      have H := abs_add_le ((U m d s k)^2/2) (V m d s k)
      rw [abs_of_nonneg (by positivity : 0≤(U m d s k)^2/2)] at H
      linarith only [H,H0,HU.2, mul_nonneg (sq_nonneg r) (sq_nonneg (T B k))]
    have H := mul_le_mul (hgeom k) H1 (abs_nonneg _) (hbase0 k |>.trans (hgeom k))
    have hT' : 2*(T B k)^2≤5*(T B k)^3 := by nlinarith [mul_nonneg (sq_nonneg (T B k)) (sub_nonneg.mpr (hT k))]
    unfold E envelope
    exact H.trans (by
      have H' := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hT' (sq_nonneg r)) (hbase0 k |>.trans (hgeom k))
      convert H' using 1 <;> ring)
  let f k := base m k*U m d s k
  let g k := base m k*((U m d s k)^2/2+V m d s k)
  let e k := cut m d s k-base m k*(1+U m d s k+(U m d s k)^2/2+V m d s k)
  have hf : Summable f := (hE.mul_left r).of_norm_bounded (fun k ↦ by simpa [Real.norm_eq_abs,f,E] using hU k)
  have hg : Summable g := (hE.mul_left (r^2)).of_norm_bounded (fun k ↦ by simpa [Real.norm_eq_abs,g,E] using hV k)
  have he : Summable e := (hE.mul_left (r^3)).of_norm_bounded (fun k ↦ by simpa [Real.norm_eq_abs,e,E] using hpoly k)
  have abs_sum (f : ℕ→ℝ) (a : ℝ) (ha : 0≤a) (h : ∀ k,|f k|≤a*E k) :
      |∑' k,f k|≤a*C₀ := by
    have H := (hE.mul_left a).of_nonneg_of_le (fun k ↦ abs_nonneg (f k)) h
    have H₁ := norm_tsum_le_tsum_norm (show Summable (fun k ↦ ‖f k‖) by simpa [Real.norm_eq_abs] using H)
    rw [Real.norm_eq_abs] at H₁
    simp_rw [Real.norm_eq_abs] at H₁
    exact H₁.trans ((H.tsum_le_tsum h (hE.mul_left a)).trans_eq (by unfold C₀; rw [tsum_mul_left]))
  have hf' : |∑' k,f k|≤r*C₀ := abs_sum f r hr hU
  have hg' : |∑' k,g k|≤r^2*C₀ := abs_sum g (r^2) (sq_nonneg _) hV
  have he' : |∑' k,e k|≤r^3*C₀ := abs_sum e (r^3) (pow_nonneg hr 3) hpoly
  have HZ : Z m d s=exp m+(∑' k,f k)+(∑' k,g k)+(∑' k,e k) := by
    unfold Z
    have h : (fun k ↦ cut m d s k)=(fun k ↦ base m k+f k+g k+e k) := by ext k; unfold f g e; ring
    rw [h,((base_sum hm).summable.add hf |>.add hg).tsum_add he,((base_sum hm).summable.add hf).tsum_add hg,
      (base_sum hm).summable.tsum_add hf,(base_sum hm).tsum_eq]
  have hAmean : Amean m d s=(∑' k,f k)/exp m := by unfold Amean f; rw [tsum_div_const]
  have hBmean : Bmean m d s=(∑' k,g k)/exp m := by unfold Bmean g; rw [tsum_div_const]
  have hExp : 1≤exp m := Real.one_le_exp_iff.mpr hm.le
  have hExp0 : 0<exp m := exp_pos _
  have hdiv (a b : ℝ) (h : |a|≤b) : |a/exp m|≤b := by
    rw [abs_div,abs_of_pos hExp0]
    exact (div_le_iff₀ hExp0).mpr (h.trans (le_mul_of_one_le_right ((abs_nonneg _).trans h) hExp))
  rw [hAmean,hBmean,HZ]
  refine ⟨?_,?_,?_⟩
  · have h : (exp m+(∑' k,f k)+(∑' k,g k)+(∑' k,e k))/exp m-1-(∑' k,f k)/exp m-(∑' k,g k)/exp m=(∑' k,e k)/exp m := by
      field_simp [hExp0.ne']; ring
    rw [h]
    simpa [mul_comm] using hdiv _ _ he'
  · simpa [mul_comm] using hdiv _ _ hf'
  · simpa [mul_comm] using hdiv _ _ hg'


/-- Algebraic logarithm transfer for the normalized partition. -/
theorem log_transfer {z a b r C : ℝ} (hC : 0≤C) (hr : 0≤r) (hr1 : r≤1)
    (hsmall : 3*C*r≤1/2) (he : |z-1-a-b|≤C*r^3)
    (ha : |a|≤C*r) (hb : |b|≤C*r^2) :
    0<z ∧ |log z-a-b+a^2/2|≤(54*C^3+C+4*C^2)*r^3 := by
  let x := z-1
  have hr2 : r^2≤r := by nlinarith [mul_nonneg hr (sub_nonneg.mpr hr1)]
  have hr3 : r^3≤r^2 := by nlinarith [mul_nonneg (sq_nonneg r) (sub_nonneg.mpr hr1)]
  have hxa : |x-a|≤2*C*r^2 := by
    have H := (abs_add_le (x-a-b) b).trans (add_le_add he hb)
    rw [sub_add_cancel] at H
    linarith [mul_le_mul_of_nonneg_left hr3 hC]
  have hx : |x|≤3*C*r := by
    have H := (abs_add_le (x-a) a).trans (add_le_add hxa ha)
    rw [sub_add_cancel] at H
    linarith [mul_le_mul_of_nonneg_left hr2 hC]
  have hxsmall : |x|≤1/2 := hx.trans hsmall
  have hpos : 0<z := by unfold x at hxsmall; linarith [(abs_le.mp hxsmall).1]
  have hp : |x+a|≤4*C*r := (abs_add_le _ _).trans (by linarith)
  have hquad : |a^2/2-x^2/2|≤4*C^2*r^3 := by
    rw [show a^2/2-x^2/2= -(x-a)*(x+a)/2 by ring,abs_div,abs_mul,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<2)]
    calc
      _≤(2*C*r^2)*(4*C*r)/2 := by gcongr
      _=_ := by ring
  have hlog := Disc2BBinomPoissonExpansion.log_remainder hxsmall
  have hlog' : |log (1+x)-x+x^2/2|≤54*C^3*r^3 := by
    calc
      _≤2*|x|^3 := hlog
      _≤2*(3*C*r)^3 := by gcongr
      _=_ := by ring
  refine ⟨hpos,?_⟩
  rw [show log z-a-b+a^2/2=(log (1+x)-x+x^2/2)+(x-a-b)+(a^2/2-x^2/2) by
    rw [show 1+x=z by unfold x; ring]; ring]
  have H := (abs_add_le ((log (1+x)-x+x^2/2)+(x-a-b)) (a^2/2-x^2/2)).trans
    (add_le_add (abs_add_le _ _) le_rfl)
  linarith only [H,hlog',he,hquad]

theorem log_partition_expansion {B : ℝ} (hB : 0<B) (J : ℕ) :
    ∃ C≥0,∃ ρ>0,∀ m d s r : ℝ,0<m → m≤B → 0≤r → r≤ρ → |d|≤r → |s|≤r →
      (∀ j : ℕ,m/((j:ℝ)+1)*clamp (X m d s j) (Y m d s j)≤majorant B J j) →
      (∀ j : ℕ,m/((j:ℝ)+1)≤majorant B J j) →
      0<Z m d s ∧
      |log (Z m d s)-m-Amean m d s-Bmean m d s+(Amean m d s)^2/2|≤C*r^3 := by
  obtain ⟨C₀,hC₀,H⟩ := partition_expansion hB J
  let ρ := min 1 (1/(6*(C₀+1)))
  refine ⟨54*C₀^3+C₀+4*C₀^2,by positivity,ρ,lt_min one_pos (by positivity),?_⟩
  intro m d s r hm hmB hr hrρ hd hs hA hbase
  have hr1 := hrρ.trans (min_le_left _ _)
  have hsml : 3*C₀*r≤1/2 := by
    have H := (le_div_iff₀ (show 0<6*(C₀+1) by positivity)).mp (hrρ.trans (min_le_right _ _))
    nlinarith
  obtain ⟨he,ha,hb⟩ := H m d s r hm hmB hr hr1 hd hs hA hbase
  have H' := log_transfer hC₀ hr hr1 hsml he ha hb
  have hZ : 0<Z m d s := by
    by_contra! hn
    exact (not_lt_of_ge (div_nonpos_of_nonpos_of_nonneg hn (exp_pos m).le)) H'.1
  refine ⟨hZ,?_⟩
  rw [log_div hZ.ne' (exp_ne_zero m),log_exp] at H'
  exact H'.2


#print axioms log_partition_expansion
#print axioms partition_expansion
end Asymptotics.Disc2BBinomNormalizer
end
