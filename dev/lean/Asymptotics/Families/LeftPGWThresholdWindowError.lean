module
public import Asymptotics.Families.LeftPGWThresholdHeatCompare

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdWindowError
open LeftPGWThresholdLocal LeftPGWThresholdLayerBound LeftPGWThresholdHeatCompare
open LeftPGWThresholdHazard LeftEWLayerSample LeftLayerKernel LayerKernel
open Twopiece4GedProfilePath
open scoped LeftLayerKernel.Burr
local notation "sp" => GB2LayerCommon.softplus

noncomputable def gain {n : ℕ} (hn : 0<n) (a : ℝ) (y : Fin n→ℝ) (k ell z : ℝ) :=
  let b := (n:ℝ)*a/ell
  F y (b,first hn y+z/b,k/b)-sharp y k (first hn y)

theorem gain_error {n : ℕ} (hn : 0<n) {a d R S B k ell z : ℝ}
    (ha : 0<a) (hd : 0<d) (hR : 0<R) (hk : 0<k) (hK : k≤2*a)
    (hell : ell∈Icc d R) (hz : z∈Icc 0 S)
    (hN : 4*R≤(n:ℝ)) (hNS : 2*R*(S+exp S)≤(n:ℝ))
    (y : Fin n→ℝ) (hy : ∀ i,0≤y i) (hB : (n:ℝ)*first hn y≤B) :
    let x : Fin n→ℝ := fun i ↦ (n:ℝ)*a*hazard a (y i)
    let H := ∑ i,exp (-(n:ℝ)*a/(4*R)*y i)
    let E := ∑ i,exp (2*a*y i)
    |gain hn a y k ell z-markGain hn x 1 (ell,z)|≤
      R*S*|drift hn y k/((n:ℝ)*a)-1|+
      ((3*R+32*R^2/d)*exp (a*B/d)*exp S/(n:ℝ))*H+
      (2*R*(S+exp S)/(n:ℝ))^2*E := by
  dsimp only
  let M := first hn y
  let b := (n:ℝ)*a/ell
  let x : Fin n→ℝ := fun i ↦ (n:ℝ)*a*hazard a (y i)
  let H := ∑ i,exp (-(n:ℝ)*a/(4*R)*y i)
  let E := ∑ i,exp (2*a*y i)
  let P := ∑ i,sp (z-b*(y i-M))
  let Q := ∑ i,sp (z-b*(hazard a (y i)-hazard a M))
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hl : 0<ell := hd.trans_le hell.1
  have hb : 0<b := by unfold b; positivity
  have hm : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn y; unfold M; rw [hi]; exact hy i
  have hS : 0≤S := hz.1.trans hz.2
  have hkr : k/b≤2*R/(n:ℝ) := by
    have he : k/b=k*ell/((n:ℝ)*a) := by unfold b; field_simp [ha.ne',hl.ne',hnR.ne']
    rw [he]
    have H := mul_le_mul hK hell.2 hl.le (by positivity : 0≤2*a)
    apply (div_le_div_iff₀ (mul_pos hnR ha) hnR).mpr
    nlinarith only [mul_le_mul_of_nonneg_right H hnR.le]
  have hNsmall : k/b*(S+exp S)≤1 := by
    have H := mul_le_mul_of_nonneg_right hkr (by positivity : 0≤S+exp S)
    apply H.trans
    rw [div_mul_eq_mul_div]
    exact (div_le_one₀ hnR).mpr hNS
  have hbk : 2*k≤b := by
    have H := (div_le_div_iff₀ hb hnR).mp hkr
    have H2 := mul_le_mul_of_nonneg_right hN hk.le
    apply (mul_le_mul_iff_left₀ (show 0<2*R by positivity)).mp
    nlinarith only [H,H2]
  have hbl : (n:ℝ)*a/R≤b := div_le_div_of_nonneg_left (by positivity) hl hell.2
  have hbu : b≤(n:ℝ)*a/d := div_le_div_of_nonneg_left (by positivity) hd hell.1
  have hBM : b*M≤a*B/d := by
    calc
      _ ≤ (n:ℝ)*a/d*M := mul_le_mul_of_nonneg_right hbu hm
      _ = a/d*((n:ℝ)*M) := by ring
      _ ≤ a/d*B := mul_le_mul_of_nonneg_left hB (by positivity)
      _ = _ := by ring
  have hHeat (i : Fin n) : exp (-(b/2)*(y i-M))≤exp (a*B/d)*exp (-(n:ℝ)*a/(4*R)*y i) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    have h1 := mul_le_mul_of_nonneg_right hbl (hy i)
    have h2 := mul_nonneg hb.le hm
    have h3 := mul_nonneg (div_nonneg (mul_nonneg hnR.le ha.le) hR.le) (hy i)
    rw [show -(n:ℝ)*a/(4*R)*y i=-((n:ℝ)*a/R*y i)/4 by ring]
    nlinarith only [hBM,h1,h2,h3]
  have hHeatSum : ∑ i,exp (-(b/2)*(y i-M))≤exp (a*B/d)*H := by
    unfold H
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun i _ ↦ hHeat i
  have hExp : ∑ i,exp (k*(y i-M))≤E := by
    apply Finset.sum_le_sum
    intro i _
    apply exp_le_exp.mpr
    exact (mul_le_mul_of_nonneg_left (sub_le_self _ hm) hk.le).trans
      (mul_le_mul_of_nonneg_right hK (hy i))
  have hErr := window_error hn y hk hb hz hNsmall hbk
  change |gain hn a y k ell z-(drift hn y k*(z/b)-P)|≤_ at hErr
  have hErr' : |gain hn a y k ell z-(drift hn y k*(z/b)-P)|≤
      (2*R/(n:ℝ))*exp S*(exp (a*B/d)*H)+
      (2*R*(S+exp S)/(n:ℝ))^2*E := by
    apply hErr.trans
    apply add_le_add
    · exact mul_le_mul (mul_le_mul_of_nonneg_right hkr (exp_pos _).le) hHeatSum
        (Finset.sum_nonneg fun i _ ↦ (exp_pos _).le) (by positivity)
    · rw [← div_mul_eq_mul_div]
      exact mul_le_mul (pow_le_pow_left₀ (by positivity) (mul_le_mul_of_nonneg_right hkr (by positivity)) 2)
        hExp (Finset.sum_nonneg fun i _ ↦ (exp_pos _).le) (by positivity)
  have hPQ : 0≤P-Q ∧ P-Q≤(32*R^2*exp (a*B/d)*exp S/(d*(n:ℝ)))*H := by
    unfold P Q H
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    exact ⟨Finset.sum_nonneg fun i _ ↦
      (softplus_compare ha hnR hd hR (by linarith) hm hB (first_le hn y i) hell hz.2).1,
      Finset.sum_le_sum fun i _ ↦
      (softplus_compare ha hnR hd hR (by linarith) hm hB (first_le hn y i) hell hz.2).2⟩
  have hQ : 0≤Q ∧ Q≤exp S*exp (a*B/d)*H := by
    constructor
    · unfold Q
      exact Finset.sum_nonneg fun i _ ↦ (GB2DoubleParetoEnvelope.softplus_lower _).trans' (le_max_right _ _)
    · unfold Q H
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i _
      apply (softplus_upper _).trans
      rw [← exp_add,← exp_add]
      apply exp_le_exp.mpr
      have hh := hazard_ge_dist ha hm (first_le hn y i)
      have HH := mul_le_mul_of_nonneg_left hh hb.le
      have H2 := mul_le_mul_of_nonneg_right hbl (hy i)
      have H3 : 0≤(n:ℝ)*a/R*y i := mul_nonneg (by positivity) (hy i)
      rw [show -(n:ℝ)*a/(4*R)*y i=-((n:ℝ)*a/R*y i)/4 by ring]
      nlinarith only [HH,H2,H3,hBM,hz.2]
  have hmark : markGain hn x 1 (ell,z)=ell*z-Q-ell/(n:ℝ)*Q := by
    unfold markGain markSum
    have hfirst : first hn x=(n:ℝ)*a*hazard a M := by
      unfold x
      rw [first_scale hn _ (by positivity),first_hazard_eq ha]
    have hpoint (i : Fin n) :
        Burr.L (exp (z+(first hn x-x i)/ell))=sp (z-b*(hazard a (y i)-hazard a M)) := by
      unfold Burr.L GB2LayerCommon.softplus
      rw [max_eq_left (exp_pos _).le,hfirst]
      unfold x b
      congr 2
      ring
    change 1*ell*z-(∑ i,Burr.L (exp (z+(first hn x-x i)/ell)))+
        (1*ell/n)*(∑ i,-Burr.L (exp (z+(first hn x-x i)/ell)))=_
    simp_rw [hpoint]
    rw [Finset.sum_neg_distrib]
    unfold Q
    ring
  have hDr : |drift hn y k*(z/b)-ell*z|≤R*S*|drift hn y k/((n:ℝ)*a)-1| := by
    have he : drift hn y k*(z/b)-ell*z=ell*z*(drift hn y k/((n:ℝ)*a)-1) := by
      unfold b
      field_simp [ha.ne',hl.ne',hnR.ne']
      <;> ring
    rw [he,abs_mul,abs_of_nonneg (mul_nonneg hl.le hz.1)]
    exact mul_le_mul_of_nonneg_right (mul_le_mul hell.2 hz.2 hz.1 hR.le) (abs_nonneg _)
  have hCQ : |ell/(n:ℝ)*Q|≤R/(n:ℝ)*(exp S*exp (a*B/d)*H) := by
    rw [abs_of_nonneg (mul_nonneg (div_nonneg hl.le hnR.le) hQ.1)]
    exact mul_le_mul (div_le_div_of_nonneg_right hell.2 hnR.le) hQ.2 hQ.1 (by positivity)
  rw [hmark,show gain hn a y k ell z-(ell*z-Q-ell/(n:ℝ)*Q)=
      (gain hn a y k ell z-(drift hn y k*(z/b)-P))+
      (drift hn y k*(z/b)-ell*z)-(P-Q)+ell/(n:ℝ)*Q by ring]
  apply (abs_add_le _ _).trans
  have he := abs_sub (gain hn a y k ell z-(drift hn y k*(z/b)-P)+(drift hn y k*(z/b)-ell*z)) (P-Q)
  have hf := abs_add_le (gain hn a y k ell z-(drift hn y k*(z/b)-P)) (drift hn y k*(z/b)-ell*z)
  rw [abs_of_nonneg hPQ.1] at he
  calc
    _ ≤ (2*R/(n:ℝ))*exp S*(exp (a*B/d)*H)+
      (2*R*(S+exp S)/(n:ℝ))^2*E+
      R*S*|drift hn y k/((n:ℝ)*a)-1|+
      (32*R^2*exp (a*B/d)*exp S/(d*(n:ℝ)))*H+
      R/(n:ℝ)*(exp S*exp (a*B/d)*H) := by linarith only [he,hf,hErr',hDr,hPQ.2,hCQ]
    _ = _ := by
      change _ = R*S*|drift hn y k/((n:ℝ)*a)-1|+
        ((3*R+32*R^2/d)*exp (a*B/d)*exp S/(n:ℝ))*H+
        (2*R*(S+exp S)/(n:ℝ))^2*E
      ring

#print axioms gain_error
end Asymptotics.LeftPGWThresholdWindowError
