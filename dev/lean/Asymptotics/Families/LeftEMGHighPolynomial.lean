module
public import Asymptotics.Families.LeftEMGNormalCubic
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGHighPolynomial
open LeftEMGNormalCubic

noncomputable def p3 (x : ℝ) := x^3/3-x
noncomputable def p4 (x : ℝ) := x^4/4-3*x^2/2+3/4
noncomputable def p5 (x : ℝ) := x^5/5-2*x^3+3*x
noncomputable def p6 (x : ℝ) := x^6/6-3*x^4+19*x^2/2-10/3
noncomputable def series (t x : ℝ) := t^3*p3 x+t^4*p4 x+t^5*p5 x+t^6*p6 x

noncomputable def rational (t x : ℝ) :=
  let u := t*x+2*t^2; 
  let r := t^2*(1-t^2)/(den t x)^2; 
  -(x+t)^2/(2*(1-t^2))-(t^2+t^4/2+t^6/3)/2+
    u+u^2/2+u^3/3+u^4/4+u^5/5+u^6/6-r+(5/2)*r^2-(37/3)*r^3+x^2/2

/-- Coefficients of the exact rational remainder after division by t^7.
The algebraic identity below checks this list in Lean. -/
noncomputable def coeffs : List (ℝ×ℕ×ℕ) :=
  [(-40960,19,0),
    (-245760,18,1),
    (-675840,17,2),
    (139264,17,0),
    (-1126400,16,3),
    (786432,16,1),
    (-1267200,15,4),
    (2027520,15,2),
    (-193536,15,0),
    (-1013760,14,5),
    (3153920,14,3),
    (-1016832,14,1),
    (-590720,13,6),
    (3283200,13,4),
    (-2386560,13,2),
    (129152,13,0),
    (-251520,12,7),
    (2399232,12,5),
    (-3354240,12,3),
    (658560,12,1),
    (-76800,11,8),
    (1257536,11,6),
    (-3116640,11,4),
    (1323360,11,2),
    (-5120,11,0),
    (-16000,10,9),
    (474240,10,7),
    (-1986048,10,5),
    (1556800,10,3),
    (-164160,10,1),
    (-2040,9,10),
    (126480,9,8),
    (-877656,9,6),
    (1201080,9,4),
    (-207360,9,2),
    (-84000,9,0),
    (-120,8,11),
    (22720,8,9),
    (-267720,8,7),
    (611016,8,5),
    (-72160,8,3),
    (-77760,8,1),
    (2460,7,10),
    (-54870,7,8),
    (197850,7,6),
    (24960,7,4),
    (-170640,7,2),
    (99428,7,0),
    (120,6,11),
    (-6960,6,9),
    (38760,6,7),
    (42540,6,5),
    (-258480,6,3),
    (92424,6,1),
    (-420,5,10),
    (4320,5,8),
    (25680,5,6),
    (-176850,5,4),
    (114930,5,2),
    (-63992,5,0),
    (240,4,9),
    (7560,4,7),
    (-65760,4,5),
    (119040,4,3),
    (-43044,4,1),
    (840,3,8),
    (-14550,3,6),
    (54720,3,4),
    (-29160,3,2),
    (23634,3,0),
    (-1560,2,7),
    (11340,2,5),
    (-21480,2,3),
    (11280,2,1),
    (1020,1,6),
    (-5370,1,4),
    (2910,1,2),
    (-3900,1,0),
    (-240,0,5),
    (1320,0,3),
    (-1380,0,1)]

noncomputable def terms (l : List (ℝ×ℕ×ℕ)) (t x : ℝ) := (l.map fun p ↦ p.1*t^p.2.1*x^p.2.2).sum
noncomputable def mass (l : List (ℝ×ℕ×ℕ)) := (l.map fun p ↦ |p.1|).sum

theorem terms_bound (l : List (ℝ×ℕ×ℕ)) {t x : ℝ} (ht : |t|≤1)
    (hdeg : ∀ p∈l,p.2.2≤11) : |terms l t x|≤mass l*(1+|x|)^11 := by
  induction l with
  | nil => simp [terms,mass]
  | cons p l ih =>
    have hB : |x|^p.2.2≤(1+|x|)^11 := by
      apply (pow_le_pow_left₀ (abs_nonneg _) (by linarith : |x|≤1+|x|) _).trans
      exact pow_le_pow_right₀ (by linarith [abs_nonneg x] : 1≤1+|x|) (hdeg p (by simp))
    have ht' : |t|^p.2.1≤1 := pow_le_one₀ (abs_nonneg _) ht
    have hm : |p.1*t^p.2.1*x^p.2.2|≤|p.1| *(1+|x|)^11 := by
      rw [abs_mul,abs_mul,abs_pow,abs_pow,mul_assoc]
      exact mul_le_mul_of_nonneg_left ((mul_le_mul ht' hB (pow_nonneg (abs_nonneg _) _) zero_le_one).trans_eq (one_mul _)) (abs_nonneg _)
    have hl := ih (fun p hp ↦ hdeg p (by simp [hp]))
    simp only [terms,mass,List.map_cons,List.sum_cons] at *
    exact (abs_add_le ..).trans (by nlinarith only [hm,hl])

theorem coeffs_degree : ∀ p∈coeffs,p.2.2≤11 := by
  intro p hp
  simp only [coeffs,List.mem_cons,List.not_mem_nil,or_false] at hp
  rcases hp with h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h|h <;> rw [h] <;> decide

theorem rational_identity {t x : ℝ} (hS : 1-t^2≠0) (hD : den t x≠0) :
    rational t x-series t x=t^7*terms coeffs t x/(60*(1-t^2)*(den t x)^6) := by
  unfold rational series p3 p4 p5 p6 terms coeffs
  simp only [List.map_cons,List.map_nil,List.sum_cons,List.sum_nil]
  field_simp [hS,hD]
  unfold den
  ring

theorem rational_bound {t x : ℝ} (ht : 0≤t) (ht1 : t≤1) (hS : 1/2≤1-t^2) (hD : 1/2≤den t x) :
    |rational t x-series t x|≤4*mass coeffs*t^7*(1+|x|)^11 := by
  have hS0 : 0<1-t^2 := by linarith
  have hD0 : 0<den t x := by linarith
  rw [rational_identity hS0.ne' hD0.ne',abs_div,abs_mul,abs_of_nonneg (pow_nonneg ht _),
    abs_of_pos (show 0<60*(1-t^2)*(den t x)^6 by positivity)]
  have h := terms_bound coeffs (x:=x) (show |t|≤1 by rwa [abs_of_nonneg ht]) coeffs_degree
  apply (div_le_iff₀ (by positivity : 0<60*(1-t^2)*(den t x)^6)).mpr
  have H := mul_le_mul_of_nonneg_left h (pow_nonneg ht 7)
  have hD6 : (1/2:ℝ)^6≤(den t x)^6 := pow_le_pow_left₀ (by norm_num) hD 6
  have hDen : 1/4≤60*(1-t^2)*(den t x)^6 := by nlinarith only [mul_le_mul hS hD6 (by norm_num : (0:ℝ)≤(1/2)^6) hS0.le]
  have hM : 0≤mass coeffs := by
    unfold mass
    exact List.sum_nonneg (fun z hz ↦ by obtain ⟨p,hp,rfl⟩ := List.mem_map.mp hz; exact abs_nonneg _)
  have H' := mul_le_mul_of_nonneg_left hDen (show 0≤4*mass coeffs*t^7*(1+|x|)^11 by positivity [hM])
  nlinarith only [H,H']

#print axioms rational_bound
end Asymptotics.LeftEMGHighPolynomial
