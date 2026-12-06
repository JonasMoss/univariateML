module

public import Asymptotics.Families.Disc2BBinomPartition
public import Asymptotics.Families.Disc2HyperPoissonLimit
import all Asymptotics.Families.Disc2BBinomPartition
import all Asymptotics.Families.Disc2BBinomPoissonExpansion
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2BBinomWeightTaylor

/-- Raw product Taylor coefficients. The factors A and B can be zero,
and the expansion is stable even if the support changes. -/
def p0 (B : ℕ→ℝ) (k : ℕ) : ℝ := ∏ j∈Finset.range k,B j

def p1 (B L : ℕ→ℝ) : ℕ→ℝ
  | 0 => 0
  | k+1 => p1 B L k*B k+p0 B k*L k

def p2 (B L Q : ℕ→ℝ) : ℕ→ℝ
  | 0 => 0
  | k+1 => p2 B L Q k*B k+p1 B L k*L k+p0 B k*Q k

/-- Product Taylor remainder with geometric majorants put into the
individual factors. No division by a perturbed cell mass is made. -/
theorem product_bound (A B L Q C : ℕ→ℝ) {r : ℝ} (hr : 0≤r) (hr1 : r≤1)
    (hA : ∀ j, |A j|≤1) (hB : ∀ j,|B j|≤1) (hC : ∀ j,0≤C j)
    (hL : ∀ j,|L j|≤r*C j) (hQ : ∀ j,|Q j|≤r^2*C j)
    (hE : ∀ j,|A j-B j-L j-Q j|≤r^3*C j) :
    ∀ k : ℕ,
      let S := ∑ j∈Finset.range k,C j
      |p0 B k|≤1 ∧ |p1 B L k|≤r*S ∧ |p2 B L Q k|≤r^2*(S+S^2) ∧
      |p0 A k-p0 B k-p1 B L k-p2 B L Q k|≤r^3*(S+3*S^2+S^3) := by
  intro k
  induction k with
  | zero => simp [p0,p1,p2]
  | succ k ih =>
    let S := ∑ j∈Finset.range k,C j
    let a := A k
    let b := B k
    let l := L k
    let q := Q k
    let c := C k
    let e := a-b-l-q
    have hS : 0≤S := Finset.sum_nonneg (fun j _ ↦ hC j)
    have hc : 0≤c := hC k
    have hl : |l|≤r*c := hL k
    have hq : |q|≤r^2*c := hQ k
    have he : |e|≤r^3*c := hE k
    have ha : |a|≤1 := hA k
    have hb : |b|≤1 := hB k
    rcases ih with ⟨hp0,hp1,hp2,herr⟩
    have hr2 : r^2≤r := by nlinarith [mul_nonneg hr (sub_nonneg.mpr hr1)]
    have hr3 : r^3≤r^2 := by nlinarith [mul_nonneg (sq_nonneg r) (sub_nonneg.mpr hr1)]
    have hqc : |q+e|≤2*r^2*c := by
      have H := (abs_add_le q e).trans (add_le_add hq he)
      have H' := mul_le_mul_of_nonneg_right hr3 hc
      linarith only [H,H']
    have hlc : |l+q+e|≤3*r*c := by
      have H := (abs_add_le (l+q) e).trans (add_le_add (abs_add_le _ _) le_rfl)
      have H' := mul_le_mul_of_nonneg_right hr2 hc
      have H'' := mul_le_mul_of_nonneg_right (hr3.trans hr2) hc
      linarith only [H,hl,hq,he,H',H'']
    have h0 : p0 B (k+1)=p0 B k*b := by unfold p0 b; exact Finset.prod_range_succ _ _
    have h0A : p0 A (k+1)=p0 A k*a := by unfold p0 a; exact Finset.prod_range_succ _ _
    have h1 : p1 B L (k+1)=p1 B L k*b+p0 B k*l := rfl
    have h2 : p2 B L Q (k+1)=p2 B L Q k*b+p1 B L k*l+p0 B k*q := rfl
    have hsum : (∑ j∈Finset.range (k+1),C j)=S+c := Finset.sum_range_succ _ _
    have H0 : |p0 B (k+1)|≤1 := by
      rw [h0,abs_mul]
      exact (mul_le_mul hp0 hb (abs_nonneg _) (by norm_num)).trans_eq (by ring)
    have H1 : |p1 B L (k+1)|≤r*(S+c) := by
      rw [h1]
      refine (abs_add_le _ _).trans ?_
      rw [abs_mul,abs_mul]
      have H := mul_le_mul hp1 hb (abs_nonneg _) (by positivity : 0≤r*S)
      have H' := mul_le_mul hp0 hl (abs_nonneg _) (by norm_num)
      linarith only [H,H']
    have H2 : |p2 B L Q (k+1)|≤r^2*((S+c)+(S+c)^2) := by
      rw [h2]
      refine ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)).trans ?_
      simp only [abs_mul]
      have H := mul_le_mul hp2 hb (abs_nonneg _) (by positivity : 0≤r^2*(S+S^2))
      have H' := mul_le_mul hp1 hl (abs_nonneg _) (by positivity : 0≤r*S)
      have H'' := mul_le_mul hp0 hq (abs_nonneg _) (by norm_num)
      have Hlast : r^2*(S+S^2)*1+r*S*(r*c)+1*(r^2*c)≤r^2*((S+c)+(S+c)^2) := by
        apply (show r^2*(S+S^2)*1+r*S*(r*c)+1*(r^2*c)=r^2*(S+S^2+S*c+c) by ring).le.trans
        exact mul_le_mul_of_nonneg_left (by nlinarith [mul_nonneg hS hc,sq_nonneg c]) (sq_nonneg r)
      linarith only [H,H',H'',Hlast]
    have heq : p0 A (k+1)-p0 B (k+1)-p1 B L (k+1)-p2 B L Q (k+1)=
      (p0 A k-p0 B k-p1 B L k-p2 B L Q k)*a+
      p0 B k*e+p1 B L k*(q+e)+p2 B L Q k*(l+q+e) := by
      rw [h0A,h0,h1,h2]
      unfold e
      ring
    have H3 : |p0 A (k+1)-p0 B (k+1)-p1 B L (k+1)-p2 B L Q (k+1)|≤
        r^3*((S+c)+3*(S+c)^2+(S+c)^3) := by
      rw [heq]
      refine ((abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)).trans ?_
      simp only [abs_mul]
      have H := mul_le_mul herr ha (abs_nonneg _) (by positivity : 0≤r^3*(S+3*S^2+S^3))
      have H' := mul_le_mul hp0 he (abs_nonneg _) (by norm_num)
      have H'' := mul_le_mul hp1 hqc (abs_nonneg _) (by positivity : 0≤r*S)
      have H''' := mul_le_mul hp2 hlc (abs_nonneg _) (by positivity : 0≤r^2*(S+S^2))
      have Hlast : r^3*(S+3*S^2+S^3)*1+1*(r^3*c)+r*S*(2*r^2*c)+r^2*(S+S^2)*(3*r*c)≤
          r^3*((S+c)+3*(S+c)^2+(S+c)^3) := by
        have H' : S+3*S^2+S^3+c+5*S*c+3*S^2*c≤(S+c)+3*(S+c)^2+(S+c)^3 := by
          nlinarith [mul_nonneg hS hc,mul_nonneg hS (sq_nonneg c),pow_nonneg hc 3,sq_nonneg c]
        have H'' := mul_le_mul_of_nonneg_left H' (pow_nonneg hr 3)
        convert H'' using 1 <;> ring
      linarith only [H,H',H'',H''',Hlast]
    rw [hsum]
    exact ⟨H0,H1,H2,H3⟩

/-- The product coefficients agree with the exponential of the first two
log-ratio terms, even if the actual factors terminate at finite support. -/
theorem product_poly_eq (B x y : ℕ→ℝ) (k : ℕ) :
    let L := fun j ↦ B j*(x j-y j)
    let Q := fun j ↦ B j*(y j^2-x j*y j)
    let U := ∑ j∈Finset.range k,(x j-y j)
    let V := ∑ j∈Finset.range k,(-(x j)^2/2+(y j)^2/2)
    p1 B L k=p0 B k*U ∧ p2 B L Q k=p0 B k*(U^2/2+V) := by
  induction k with
  | zero => simp [p0,p1,p2]
  | succ k ih =>
    dsimp only at ih ⊢
    rw [p1,p2,ih.1,ih.2]
    simp only [p0,Finset.prod_range_succ]
    simp only [Finset.sum_range_succ]
    change _=_ ∧ _=_
    constructor <;> ring


/-- A clipped rational factor has a global third-order Taylor majorant.
The clipping handles a moving finite support; on the local Taylor collar
it is exactly the unclipped rational function. -/
noncomputable def clamp (x y : ℝ) := max 0 (1+x)/max (1/2) (1+y)

theorem clamp_bound (x y : ℝ) :
    |clamp x y-1-(x-y)-(y^2-x*y)|≤40*(|x|+|y|)^3 := by
  let t := |x|+|y|
  have ht : 0≤t := by unfold t; positivity
  have hxy : |x-y|≤t := abs_sub _ _
  have hQ : |y^2-x*y|≤t^2 := by
    rw [show y^2-x*y=y*(y-x) by ring,abs_mul,abs_sub_comm y x,pow_two]
    exact mul_le_mul (by unfold t; linarith [abs_nonneg x]) hxy (abs_nonneg _) ht
  by_cases h : t≤1/2
  · have hx : 0≤1+x := by unfold t at h; linarith [neg_abs_le x,abs_nonneg y]
    have hy : 1/2≤1+y := by unfold t at h; linarith [neg_abs_le y,abs_nonneg x]
    have hy0 : 0<1+y := by linarith
    rw [clamp,max_eq_right hx,max_eq_right hy]
    have he : (1+x)/(1+y)-1-(x-y)-(y^2-x*y)=(x-y)*y^2/(1+y) := by field_simp [hy0.ne']; ring
    rw [he,abs_div,abs_mul,abs_pow,abs_of_pos hy0]
    apply (div_le_iff₀ hy0).mpr
    have H : |x-y| * |y|^2≤t*t^2 := mul_le_mul hxy
      (pow_le_pow_left₀ (abs_nonneg _) (by unfold t; linarith [abs_nonneg x]) 2) (by positivity) ht
    nlinarith [mul_nonneg (pow_nonneg ht 3) (sub_nonneg.mpr hy)]
  · have ht' : 1/2<t := lt_of_not_ge h
    have hD : 0<max (1/2:ℝ) (1+y) := (by norm_num : 0<(1/2:ℝ)).trans_le (le_max_left _ _)
    have hF0 : 0≤clamp x y := by unfold clamp; positivity
    have hF : clamp x y≤2*(1+t) := by
      unfold clamp
      apply (div_le_iff₀ hD).mpr
      have H : max 0 (1+x)≤1+t := max_le (by linarith) (by unfold t; linarith [le_abs_self x,abs_nonneg y])
      have H' := mul_le_mul_of_nonneg_left (le_max_left (1/2:ℝ) (1+y)) (show 0≤2*(1+t) by linarith)
      linarith only [H,H']
    have H : |clamp x y-1-(x-y)-(y^2-x*y)|≤3+3*t+t^2 := by
      have H := (abs_sub (clamp x y-1-(x-y)) (y^2-x*y)).trans
        (add_le_add ((abs_sub (clamp x y-1) (x-y)).trans (add_le_add (abs_sub (clamp x y) 1) le_rfl)) le_rfl)
      rw [abs_of_nonneg hF0,abs_one] at H
      linarith only [H,hF,hxy,hQ]
    have H1 : 1≤2*t := by linarith
    have H2 : 1≤4*t^2 := by nlinarith [mul_nonneg (sub_nonneg.mpr H1) (show 0≤2*t+1 by positivity)]
    have H3 : 1≤8*t^3 := by nlinarith [mul_nonneg (sub_nonneg.mpr H2) (show 0≤2*t by positivity), H1]
    have H4 : t≤4*t^3 := by nlinarith [mul_nonneg ht (sub_nonneg.mpr H2)]
    have H5 : t^2≤2*t^3 := by nlinarith [mul_nonneg (sq_nonneg t) (sub_nonneg.mpr H1)]
    exact H.trans (by nlinarith)



open BetaBinomialPoissonEffective
open Disc2BBinomPoissonExpansion (X Y)

noncomputable def H (B : ℝ) (j : ℕ) := 8*(B+1)^2*((j:ℝ)+1)^2

theorem XY_bound {B m d s r : ℝ} (hm : 0<m) (hB : m≤B) (hr : 0≤r)
    (hd : |d|≤r) (hs : |s|≤r) (j : ℕ) :
    |X m d s j|+|Y m d s j|≤H B j*r := by
  have hB0 : 0<B := hm.trans_le hB
  have hj : 0≤(j:ℝ) := Nat.cast_nonneg _
  let b := d+(m+1)*s
  have hb : |b|≤(B+2)*r := by
    unfold b
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_of_pos (by positivity : 0<m+1)]
    have hh := mul_le_mul (by linarith : m+1≤B+1) hs (abs_nonneg _) (by positivity)
    linarith only [hh,hd]
  have hX : |X m d s j|≤(B+2)*r*j+r*(j:ℝ)^2 := by
    change |b*(j:ℝ)-s*(j:ℝ)^2|≤_
    refine (abs_sub _ _).trans ?_
    simp only [abs_mul,abs_of_nonneg hj,abs_of_nonneg (sq_nonneg (j:ℝ))]
    exact add_le_add (mul_le_mul_of_nonneg_right hb hj) (mul_le_mul_of_nonneg_right hs (sq_nonneg _))
  have hY : |Y m d s j|≤B*(B+2)*r+B*r*((j:ℝ)+1) := by
    change |m*b-m*s*((j:ℝ)+1)|≤_
    refine (abs_sub _ _).trans ?_
    simp only [abs_mul,abs_of_pos hm,abs_of_nonneg (by positivity : 0≤(j:ℝ)+1)]
    exact add_le_add (by
      have H := mul_le_mul hB hb (abs_nonneg _) hB0.le
      linarith only [H]) (by
      exact mul_le_mul_of_nonneg_right (mul_le_mul hB hs (abs_nonneg _) hB0.le) (by positivity))
  have hpoly : (B+2)*(j:ℝ)+(j:ℝ)^2+B*(B+2)+B*((j:ℝ)+1)≤H B j := by
    unfold H
    nlinarith [mul_nonneg hB0.le hj,mul_nonneg (sq_nonneg B) hj,mul_nonneg hB0.le (sq_nonneg (j:ℝ)),
      mul_nonneg (sq_nonneg B) (sq_nonneg (j:ℝ))]
  have Hp := mul_le_mul_of_nonneg_right hpoly hr
  linarith only [hX,hY,Hp]

noncomputable def C (B : ℝ) (j : ℕ) := 40*(H B j)^3
noncomputable def majorant (B : ℝ) (J j : ℕ) := if j<J then 1+4*B else 1/2

theorem H_one {B : ℝ} (hB : 0<B) (j : ℕ) : 1≤H B j := by
  unfold H
  have h1 : 1≤(B+1)^2 := by nlinarith [sq_nonneg B]
  have h2 : 1≤((j:ℝ)+1)^2 := by nlinarith [Nat.cast_nonneg (α:=ℝ) j,sq_nonneg (j:ℝ)]
  have H := mul_le_mul h1 h2 (by norm_num) (by positivity : 0≤(B+1)^2)
  nlinarith

theorem majorant_pos {B : ℝ} (hB : 0<B) (J j : ℕ) : 0<majorant B J j := by unfold majorant; split <;> positivity

theorem majorant_prod {B : ℝ} (hB : 0<B) (J k : ℕ) :
    p0 (majorant B J) k≤(2*(1+4*B))^J*(1/2:ℝ)^k := by
  have he : p0 (majorant B J) k=(1+4*B)^(min J k)*(1/2:ℝ)^(k-min J k) := by
    induction k with
    | zero => simp [p0]
    | succ k ih =>
      rw [p0,Finset.prod_range_succ,← p0,ih]
      by_cases hk : k<J
      · rw [majorant,if_pos hk,min_eq_right hk.le,min_eq_right (by omega : k+1≤J)]
        simp [pow_succ]
      · rw [majorant,if_neg hk,min_eq_left (by omega : J≤k),min_eq_left (by omega : J≤k+1)]
        rw [show k+1-J=k-J+1 by omega,pow_succ]
        ring
  rw [he]
  have e : (1+4*B)^(min J k)*(1/2:ℝ)^(k-min J k)=
      (2*(1+4*B))^(min J k)*(1/2:ℝ)^k := by
    let h := min J k
    change (1+4*B)^h*(1/2:ℝ)^(k-h)=(2*(1+4*B))^h*(1/2:ℝ)^k
    have hh : (2*(1+4*B))^h*(1/2:ℝ)^h=(1+4*B)^h := by
      rw [← mul_pow]
      congr 1
      ring
    rw [← hh,mul_assoc,← pow_add,Nat.add_sub_of_le (show h≤k from min_le_right _ _)]
  rw [e]
  exact mul_le_mul_of_nonneg_right (pow_le_pow_right₀ (by linarith : 1≤2*(1+4*B)) (min_le_left _ _)) (by positivity)

noncomputable def cut (m d s : ℝ) (k : ℕ) : ℝ :=
  p0 (fun j ↦ m/((j:ℝ)+1)*clamp (X m d s j) (Y m d s j)) k

noncomputable def U (m d s : ℝ) (k : ℕ) := ∑ j∈Finset.range k,(X m d s j-Y m d s j)
noncomputable def V (m d s : ℝ) (k : ℕ) := ∑ j∈Finset.range k,(-(X m d s j)^2/2+(Y m d s j)^2/2)

noncomputable def base (m : ℝ) (k : ℕ) := m^k/(k.factorial:ℝ)

theorem base_prod (m : ℝ) (k : ℕ) : p0 (fun j ↦ m/((j:ℝ)+1)) k=base m k := by
  induction k with
  | zero => simp [p0,base]
  | succ k ih =>
    rw [p0,Finset.prod_range_succ,← p0,ih,base,base,pow_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
    field_simp

/-- Uniform second-order expansion of cut weights. Only the physical
geometric domination enters here; no likelihood expansion is assumed. -/
theorem cut_remainder {B m d s r : ℝ} (hm : 0<m) (hB : m≤B)
    (hr : 0≤r) (hr1 : r≤1) (hd : |d|≤r) (hs : |s|≤r) (J : ℕ)
    (hA : ∀ j : ℕ, m/((j:ℝ)+1)*clamp (X m d s j) (Y m d s j)≤majorant B J j)
    (hB' : ∀ j : ℕ,m/((j:ℝ)+1)≤majorant B J j) (k : ℕ) :
    |cut m d s k-base m k*(1+U m d s k+(U m d s k)^2/2+V m d s k)|≤
      r^3*((2*(1+4*B))^J*(1/2:ℝ)^k)*
        ((∑ j∈Finset.range k,C B j)+3*(∑ j∈Finset.range k,C B j)^2+(∑ j∈Finset.range k,C B j)^3) := by
  let P := majorant B J
  let A (j : ℕ) := m/((j:ℝ)+1)*clamp (X m d s j) (Y m d s j)/P j
  let B₀ (j : ℕ) := m/((j:ℝ)+1)/P j
  let L (j : ℕ) := B₀ j*(X m d s j-Y m d s j)
  let Q (j : ℕ) := B₀ j*((Y m d s j)^2-X m d s j*Y m d s j)
  have hB0 : 0<B := hm.trans_le hB
  have hP j : 0<P j := majorant_pos hB0 J j
  have hA0 j : |A j|≤1 := by
    unfold A
    rw [abs_of_nonneg (by unfold clamp; positivity [hP j])]
    exact (div_le_one (hP j)).mpr (hA j)
  have hB₀ j : |B₀ j|≤1 := by
    unfold B₀
    rw [abs_of_nonneg (by positivity [hP j])]
    exact (div_le_one (hP j)).mpr (hB' j)
  have hC j : 0≤C B j := by unfold C H; positivity
  have hL j : |L j|≤r*C B j := by
    unfold L
    rw [abs_mul]
    have H' := (abs_sub (X m d s j) (Y m d s j)).trans (XY_bound hm hB hr hd hs j)
    have H'' := mul_le_mul (hB₀ j) H' (abs_nonneg _) zero_le_one
    have hH := H_one hB0 j
    have hH' : H B j≤C B j := by
      unfold C
      nlinarith [mul_nonneg (sq_nonneg (H B j)) (sub_nonneg.mpr hH),mul_nonneg (show 0≤H B j by linarith) (sub_nonneg.mpr hH)]
    exact H''.trans (by nlinarith [mul_le_mul_of_nonneg_right hH' hr])
  have hQ j : |Q j|≤r^2*C B j := by
    unfold Q
    rw [abs_mul,show (Y m d s j)^2-X m d s j*Y m d s j=Y m d s j*(Y m d s j-X m d s j) by ring,abs_mul]
    have H' := XY_bound hm hB hr hd hs j
    have hY : |Y m d s j|≤H B j*r := by linarith [abs_nonneg (X m d s j)]
    have hD : |Y m d s j-X m d s j|≤H B j*r := (abs_sub _ _).trans (by linarith)
    have H'' := mul_le_mul (hB₀ j) (mul_le_mul hY hD (abs_nonneg _) (by unfold H; positivity : 0≤H B j*r)) (by positivity) zero_le_one
    have hH := H_one hB0 j
    have hH' : (H B j)^2≤C B j := by
      unfold C
      nlinarith [mul_nonneg (sq_nonneg (H B j)) (sub_nonneg.mpr hH)]
    exact H''.trans (by nlinarith [mul_le_mul_of_nonneg_right hH' (sq_nonneg r)])
  have hE j : |A j-B₀ j-L j-Q j|≤r^3*C B j := by
    have he : A j-B₀ j-L j-Q j=B₀ j*(clamp (X m d s j) (Y m d s j)-1-
        (X m d s j-Y m d s j)-((Y m d s j)^2-X m d s j*Y m d s j)) := by unfold A B₀ L Q; ring
    rw [he,abs_mul]
    have H' := (clamp_bound (X m d s j) (Y m d s j)).trans (mul_le_mul_of_nonneg_left
      (pow_le_pow_left₀ (by positivity) (XY_bound hm hB hr hd hs j) 3) (by norm_num))
    have H'' := mul_le_mul (hB₀ j) H' (abs_nonneg _) zero_le_one
    exact H''.trans_eq (by unfold C; ring)
  have H' := (product_bound A B₀ L Q (C B) hr hr1 hA0 hB₀ hC hL hQ hE k).2.2.2
  have hpoly := product_poly_eq B₀ (fun j : ℕ ↦ X m d s j) (fun j : ℕ ↦ Y m d s j) k
  change p1 B₀ L k=p0 B₀ k*U m d s k ∧ p2 B₀ L Q k=p0 B₀ k*((U m d s k)^2/2+V m d s k) at hpoly
  rw [hpoly.1,hpoly.2] at H'
  have hP0 : 0<p0 P k := by unfold p0; exact Finset.prod_pos (fun j _ ↦ hP j)
  have hprodA : p0 P k*p0 A k=cut m d s k := by
    unfold p0 cut
    rw [← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro j _
    unfold A
    field_simp [(hP j).ne']
  have hprodB : p0 P k*p0 B₀ k=base m k := by
    rw [← base_prod]
    unfold p0
    rw [← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro j _
    unfold B₀
    field_simp [(hP j).ne']
  have H'' := mul_le_mul_of_nonneg_left H' hP0.le
  rw [← abs_of_pos hP0,← abs_mul] at H''
  have he : p0 P k*(p0 A k-p0 B₀ k-p0 B₀ k*U m d s k-p0 B₀ k*((U m d s k)^2/2+V m d s k))=
      cut m d s k-base m k*(1+U m d s k+(U m d s k)^2/2+V m d s k) := by
    rw [← hprodA,← hprodB]
    ring
  rw [he,abs_of_pos hP0] at H''
  refine H''.trans ?_
  rw [show p0 P k*(r^3*((∑ j∈Finset.range k,C B j)+3*(∑ j∈Finset.range k,C B j)^2+(∑ j∈Finset.range k,C B j)^3))=
    r^3*p0 P k*((∑ j∈Finset.range k,C B j)+3*(∑ j∈Finset.range k,C B j)^2+(∑ j∈Finset.range k,C B j)^3) by ring]
  have hsum : 0≤∑ j∈Finset.range k,C B j := Finset.sum_nonneg fun j _ ↦ hC j
  gcongr
  exact majorant_prod hB0 J k



/-- At a physical label the clipped factors are the actual adjacent
ratios up to the support endpoint and zero thereafter. -/
theorem physical_factor {m u t : ℝ} (hm : 0<m) (hu : 0≤u) (ht : 0≤t)
    (hsmall : m*t*(1+u)≤1/2) (j : ℕ) :
    let q := effectiveChart m u t
    let a := m/((j:ℝ)+1)*clamp (X m q.2.1 q.2.2 j) (Y m q.2.1 q.2.2 j)
    ((t*(j:ℝ)≤1 → a=scaledRatio m u t j/((j:ℝ)+1)) ∧
      (1≤t*(j:ℝ) → a=0)) := by
  intro q a
  have heX : 1+X m q.2.1 q.2.2 j=(1-t*(j:ℝ))*(1+u*j) := by unfold X q effectiveChart; ring
  have heY : 1+Y m q.2.1 q.2.2 j=denominator m u t j := by unfold Y q denominator effectiveChart; ring
  refine ⟨?_,?_⟩
  · intro h
    have hX : 0≤1+X m q.2.1 q.2.2 j := by rw [heX]; positivity [sub_nonneg.mpr h]
    have hY : 1/2≤1+Y m q.2.1 q.2.2 j := by
      rw [heY]
      unfold denominator
      have H := mul_le_mul_of_nonneg_left h (show 0≤m*u by positivity)
      nlinarith only [hsmall,H]
    unfold a clamp
    rw [max_eq_right hX,max_eq_right hY,heX,heY]
    unfold scaledRatio denominator
    ring
  · intro h
    have hX : 1+X m q.2.1 q.2.2 j≤0 := by
      rw [heX]
      exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) (by positivity)
    simp [a,clamp,max_eq_left hX]

theorem physical_majorant {B m u t : ℝ} (hm : 0<m) (hmB : m≤B)
    (hu : 0≤u) (hu1 : u≤1) (ht : 0≤t) (hsmall : m*t*(1+u)≤1/2)
    (huB : 8*B*u≤1) (J : ℕ) (hJ : 8*B≤(J:ℝ)+1) :
    let q := effectiveChart m u t
    (∀ j : ℕ,m/((j:ℝ)+1)*clamp (X m q.2.1 q.2.2 j) (Y m q.2.1 q.2.2 j)≤majorant B J j) ∧
      ∀ j : ℕ,m/((j:ℝ)+1)≤majorant B J j := by
  intro q
  have hB : 0<B := hm.trans_le hmB
  constructor
  · intro j
    rcases le_total (1:ℝ) (t*j) with h|h
    · rw [(physical_factor hm hu ht hsmall j).2 h]
      exact (majorant_pos hB J j).le
    · rw [(physical_factor hm hu ht hsmall j).1 h]
      by_cases hj : j<J
      · rw [majorant,if_pos hj]
        have hD : 1/2≤denominator m u t j := by
          unfold denominator
          have H := mul_le_mul_of_nonneg_left h (show 0≤m*u by positivity)
          nlinarith only [H,hsmall]
        have hD0 : 0<denominator m u t j := by linarith
        have hnum : m*(1-t*j)*(1+u*j)≤m*(1+u*j) := by
          have H := mul_le_mul_of_nonneg_right (show 1-t*j≤1 by nlinarith [mul_nonneg ht (Nat.cast_nonneg (α:=ℝ) j)]) (show 0≤m*(1+u*j) by positivity)
          nlinarith only [H]
        have H : scaledRatio m u t j≤2*m*(1+u*j) := by
          apply (div_le_iff₀ hD0).mpr
          have H := mul_le_mul_of_nonneg_left hD (show 0≤2*m*(1+u*j) by positivity)
          nlinarith only [H,hnum]
        apply (div_le_iff₀ (by positivity : 0<(j:ℝ)+1)).mpr
        have hh : 1+u*j≤(j:ℝ)+1 := by nlinarith [mul_le_mul_of_nonneg_right hu1 (Nat.cast_nonneg (α:=ℝ) j)]
        have H' := mul_le_mul (show 2*m≤4*B by linarith) hh (by positivity) (by positivity)
        nlinarith
      · rw [majorant,if_neg hj]
        exact Disc2BBinomPoissonExpansion.tail_ratio hm hmB hu ht (Nat.cast_nonneg _) h hsmall huB
          (hJ.trans (show (J:ℝ)+1≤(j:ℝ)+1 by exact_mod_cast Nat.succ_le_succ (Nat.le_of_not_gt hj)))
  · intro j
    by_cases hj : j<J
    · rw [majorant,if_pos hj]
      apply (div_le_iff₀ (by positivity : 0<(j:ℝ)+1)).mpr
      nlinarith [mul_nonneg hB.le (Nat.cast_nonneg (α:=ℝ) j)]
    · rw [majorant,if_neg hj]
      apply (div_le_iff₀ (by positivity : 0<(j:ℝ)+1)).mpr
      have H : (J:ℝ)≤j := by exact_mod_cast Nat.le_of_not_gt hj
      linarith

theorem physical_cut {N : ℕ} {a b : ℝ} (hN : 0<N) (ha : 0<a) (hb : 0<b)
    (hsmall : ((N:ℝ)*a/(a+b))*(N:ℝ)⁻¹*(1+a⁻¹)≤1/2) (k : ℕ) :
    let m := (N:ℝ)*a/(a+b)
    let q := effectiveChart m a⁻¹ (N:ℝ)⁻¹
    cut m q.2.1 q.2.2 k=
      if k≤N then Disc2BBinomPartition.weight m q.2.1 q.2.2 k else 0 := by
  intro m q
  have hm : 0<m := by unfold m; positivity
  have hn : 0<(N:ℝ) := by exact_mod_cast hN
  by_cases hk : k≤N
  · rw [if_pos hk]
    unfold cut p0 Disc2BBinomPartition.weight
    apply Finset.prod_congr rfl
    intro j hj
    have hj' : j<N := (Finset.mem_range.mp hj).trans_le hk
    have h : (N:ℝ)⁻¹*j≤1 := by rw [inv_mul_eq_div]; exact (div_le_one hn).mpr (by exact_mod_cast hj'.le)
    dsimp [q]
    rw [(physical_factor hm (inv_nonneg.mpr ha.le) (inv_nonneg.mpr hn.le) hsmall j).1 h]
    rw [chartRatio_eq]
  · rw [if_neg hk]
    unfold cut p0
    apply Finset.prod_eq_zero (i:=N) (Finset.mem_range.mpr (lt_of_not_ge hk))
    exact (physical_factor hm (inv_nonneg.mpr ha.le) (inv_nonneg.mpr hn.le) hsmall N).2
      (by rw [inv_mul_cancel₀ hn.ne'])


#print axioms physical_cut
#print axioms cut_remainder
#print axioms clamp_bound
#print axioms product_bound
#print axioms product_poly_eq
end Asymptotics.Disc2BBinomWeightTaylor
end
