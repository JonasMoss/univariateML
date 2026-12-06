module
public import Asymptotics.Families.LeftPGWThresholdHeat

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdHeatCompare
open LeftPGWThresholdHazard LeftPGWThresholdHeat Twopiece4GedProfilePath

theorem hazard_error {a y : ℝ} (ha : 0<a) (hy : 0≤y) :
    0≤hazard a y-y ∧ hazard a y-y≤a*y^2*exp (a*y) := by
  have hh : 0≤a*y := mul_nonneg ha.le hy
  unfold hazard
  have he : (exp (a*y)-1)/a-y=(exp (a*y)-1-a*y)/a := by field_simp [ha.ne']
  rw [he]
  refine ⟨div_nonneg (by linarith [add_one_le_exp (a*y)]) ha.le,?_⟩
  apply (div_le_iff₀ ha).mpr
  by_cases h : a*y≤1
  · have H := (abs_exp_sub_one_sub_id_le (show |a*y|≤1 by rwa [abs_of_nonneg hh]))
    have H' := (le_abs_self _).trans H
    have he := mul_le_mul_of_nonneg_left (one_le_exp_iff.mpr hh) (sq_nonneg (a*y))
    nlinarith only [H',he]
  · have H : 1≤(a*y)^2 := by nlinarith
    have he := mul_le_mul_of_nonneg_right H (exp_pos (a*y)).le
    nlinarith only [he,hh]

theorem heat_point {a N d R B M y ell : ℝ} (ha : 0<a) (hN : 0<N) (hd : 0<d)
    (hR : 0<R) (hNlarge : 2*R≤N) (hM : 0≤M) (hMB : N*M≤B) (hy : M≤y)
    (hell : ell∈Icc d R) :
    let c := N*a/ell
    let x := exp (-c*(y-M))
    let h := exp (-c*(hazard a y-hazard a M))
    0≤x-h ∧ x-h≤(32*R^2*exp (a*B/d)/(d*N))*exp (-N*a/(4*R)*y) := by
  dsimp only
  let c := N*a/ell
  have hl : 0<ell := hd.trans_le hell.1
  have hc : 0<c := by unfold c; positivity
  have hy0 : 0≤y := hM.trans hy
  have hδ : 0≤hazard a y-hazard a M-(y-M) :=
    sub_nonneg.mpr (hazard_ge_dist ha hM hy)
  have hδ' : hazard a y-hazard a M-(y-M)≤a*y^2*exp (a*y) := by
    linarith [(hazard_error ha hy0).2,(hazard_error ha hM).1]
  have hce : c≤N*a/d := div_le_div_of_nonneg_left (by positivity) hd hell.1
  have hcl : N*a/R≤c := div_le_div_of_nonneg_left (by positivity) hl hell.2
  have hca : N*a/(2*R)≤c-a := by
    apply (le_trans _ (sub_le_sub_right hcl a))
    apply (le_sub_iff_add_le).mpr
    field_simp [hR.ne']
    linarith only [hNlarge]
  have hCB : c*M≤a*B/d := by
    calc
      _ ≤ N*a/d*M := mul_le_mul_of_nonneg_right hce hM
      _ = a/d*(N*M) := by ring
      _ ≤ a/d*B := mul_le_mul_of_nonneg_left hMB (by positivity)
      _ = a*B/d := by ring
  have hx : exp (-c*(y-M))-exp (-c*(hazard a y-hazard a M)) =
      exp (-c*(y-M))*(1-exp (-c*(hazard a y-hazard a M-(y-M)))) := by
    rw [mul_sub (exp (-c*(y-M))) 1, mul_one,← exp_add]
    congr 2
    ring
  rw [hx]
  refine ⟨mul_nonneg (exp_pos _).le (sub_nonneg.mpr (exp_le_one_iff.mpr (by nlinarith only [mul_nonneg hc.le hδ]))),?_⟩
  have h1 : 1-exp (-c*(hazard a y-hazard a M-(y-M)))≤c*(hazard a y-hazard a M-(y-M)) := by
    linarith [add_one_le_exp (-c*(hazard a y-hazard a M-(y-M)))]
  have h2 : y^2*exp (-N*a/(2*R)*y)≤(32*R^2/(N^2*a^2))*exp (-N*a/(4*R)*y) := by
    let t := N*a/(4*R)*y
    have ht : 0≤t := by unfold t; positivity
    have hp := pow_div_factorial_le_exp t ht 2
    norm_num at hp
    have hpow : y^2≤(32*R^2/(N^2*a^2))*exp t := by
      rw [div_mul_eq_mul_div]
      apply (le_div_iff₀ (show 0<N^2*a^2 by positivity)).mpr
      -- rearrange without divisions
      have H : t^2= N^2*a^2*y^2/(16*R^2) := by unfold t; ring
      rw [H] at hp
      have H' : N^2*a^2*y^2≤32*R^2*exp t := by
        rw [mul_comm (32*R^2) (exp t)]
        apply (div_le_iff₀ (show 0<32*R^2 by positivity)).mp
        convert hp using 1 <;> ring
      nlinarith only [H']
    calc
      _ ≤ ((32*R^2/(N^2*a^2))*exp t)*exp (-N*a/(2*R)*y) :=
        mul_le_mul_of_nonneg_right hpow (exp_pos _).le
      _ = _ := by rw [mul_assoc,← exp_add]; congr 2; unfold t; ring
  calc
    _ ≤ exp (-c*(y-M))*(c*(hazard a y-hazard a M-(y-M))) :=
      mul_le_mul_of_nonneg_left h1 (exp_pos _).le
    _ ≤ exp (-c*(y-M))*(c*(a*y^2*exp (a*y))) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hδ' hc.le) (exp_pos _).le
    _ = c*a*exp (c*M)*(y^2*exp (-(c-a)*y)) := by
      rw [show -c*(y-M)=c*M-c*y by ring,exp_sub,show -(c-a)*y=a*y-c*y by ring,exp_sub]
      ring
    _ ≤ (N*a/d)*a*exp (a*B/d)*(y^2*exp (-N*a/(2*R)*y)) := by
      gcongr
      rw [neg_mul,neg_div]
      exact neg_le_neg hca
    _ ≤ (N*a/d)*a*exp (a*B/d)*((32*R^2/(N^2*a^2))*exp (-N*a/(4*R)*y)) :=
      mul_le_mul_of_nonneg_left h2 (by positivity)
    _ = _ := by field_simp [hN.ne',ha.ne',hd.ne']

theorem first_hazard_eq {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) :
    first hn (fun i ↦ hazard a (y i))=hazard a (first hn y) := by
  obtain ⟨i,hi⟩ := first_witness hn y
  rw [hi]
  exact first_eq hn _ (fun j ↦ (hazard_mono ha).monotone (by rw [← hi]; exact first_le hn y j))

theorem first_scale {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c : ℝ} (hc : 0≤c) :
    first hn (fun i ↦ c*x i)=c*first hn x := by
  obtain ⟨i,hi⟩ := first_witness hn x
  rw [hi]
  exact first_eq hn _ (fun j ↦ mul_le_mul_of_nonneg_left (by rw [← hi]; exact first_le hn x j) hc)

theorem log1p_diff {x y : ℝ} (hy : 0≤y) (hxy : y≤x) :
    0≤log (1+x)-log (1+y) ∧ log (1+x)-log (1+y)≤x-y := by
  refine ⟨sub_nonneg.mpr (log_le_log (by linarith) (by linarith)),?_⟩
  rw [← log_div (by linarith) (by linarith)]
  apply (log_le_sub_one_of_pos (div_pos (show 0<1+x by linarith) (show 0<1+y by linarith))).trans
  apply (sub_le_iff_le_add).mpr
  apply (div_le_iff₀ (show 0<1+y by linarith)).mpr
  nlinarith [mul_nonneg hy (sub_nonneg.mpr hxy)]

theorem softplus_compare {a N d R B M y ell z S : ℝ} (ha : 0<a) (hN : 0<N) (hd : 0<d)
    (hR : 0<R) (hNlarge : 2*R≤N) (hM : 0≤M) (hMB : N*M≤B) (hy : M≤y)
    (hell : ell∈Icc d R) (hz : z≤S) :
    let c := N*a/ell
    let x := GB2LayerCommon.softplus (z-c*(y-M))
    let h := GB2LayerCommon.softplus (z-c*(hazard a y-hazard a M))
    0≤x-h ∧ x-h≤(32*R^2*exp (a*B/d)*exp S/(d*N))*exp (-N*a/(4*R)*y) := by
  dsimp only
  let c := N*a/ell
  have H := heat_point ha hN hd hR hNlarge hM hMB hy hell
  dsimp only at H
  unfold GB2LayerCommon.softplus
  rw [sub_eq_add_neg z,sub_eq_add_neg z,exp_add,exp_add,← neg_mul,← neg_mul]
  have hh := log1p_diff (show 0≤exp z*exp (-c*(hazard a y-hazard a M)) by positivity)
    (mul_le_mul_of_nonneg_left (sub_nonneg.mp H.1) (exp_pos z).le)
  refine ⟨hh.1,hh.2.trans ?_⟩
  rw [← mul_sub]
  calc
    _ ≤ exp z*((32*R^2*exp (a*B/d)/(d*N))*exp (-N*a/(4*R)*y)) :=
      mul_le_mul_of_nonneg_left H.2 (exp_pos z).le
    _ ≤ exp S*((32*R^2*exp (a*B/d)/(d*N))*exp (-N*a/(4*R)*y)) :=
      mul_le_mul_of_nonneg_right (exp_le_exp.mpr hz) (by positivity)
    _ = _ := by ring

#print axioms softplus_compare
#print axioms heat_point
end Asymptotics.LeftPGWThresholdHeatCompare
