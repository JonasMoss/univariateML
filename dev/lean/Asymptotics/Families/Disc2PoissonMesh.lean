module

public import Asymptotics.Families.BNBinomPoissonCorner
public import Asymptotics.Families.HyperLargePopulationChart
import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2PoissonMesh

/-- In the nonnegative combined reciprocal-shape coordinate, all positive
directions are feasible at every sufficiently large scale in the continuous
beta-negative-binomial model. This uses equal labels, not a sign choice. -/
theorem bnbinom_recovery {m c : ℝ} (hm : 0<m) (hc : 0<c) (z : ℝ) :
    ∀ᶠ s : ℝ in atTop, ∃ r a b : ℝ, 0<r ∧ 0<a ∧ 0<b ∧
      s*(r*b/(a+r+b)-m)=z ∧ s*(r⁻¹+b⁻¹)=c := by
  filter_upwards [eventually_gt_atTop (max (2*|z|/m+1) (2*c*m+1))] with s hs
  have hs0 : 0<s := by linarith [le_max_left (2*|z|/m+1) (2*c*m+1),div_nonneg (by positivity : 0≤2*|z|) hm.le]
  let M := m+z/s
  have hM : 0<M := by
    have H : |z|/s<m/2 := by
      apply (div_lt_iff₀ hs0).mpr
      have h := (div_lt_iff₀ hm).mp (show 2*|z|/m<s by linarith [le_max_left (2*|z|/m+1) (2*c*m+1)])
      nlinarith
    unfold M
    have H' : |z/s|<m/2 := by rwa [abs_div,abs_of_pos hs0]

    linarith [(abs_lt.mp H').1]
  have hM2 : M<2*m := by
    have H : |z|/s<m/2 := by
      apply (div_lt_iff₀ hs0).mpr
      have h := (div_lt_iff₀ hm).mp (show 2*|z|/m<s by linarith [le_max_left (2*|z|/m+1) (2*c*m+1)])
      nlinarith
    have H' : |z/s|<m/2 := by rwa [abs_div,abs_of_pos hs0]

    unfold M
    linarith [(abs_lt.mp H').2]
  let r := 2*s/c
  have hr : 0<r := by unfold r; positivity
  let a := r^2/M-2*r
  have ha : 0<a := by
    have hsM : c*M<s := by
      have H := mul_lt_mul_of_pos_left hM2 hc
      linarith [le_max_right (2*|z|/m+1) (2*c*m+1)]
    have hrM : 2*M<r := by
      unfold r
      apply (lt_div_iff₀ hc).mpr
      nlinarith
    unfold a
    apply sub_pos.mpr
    apply (lt_div_iff₀ hM).mpr
    nlinarith [mul_pos hr (sub_pos.mpr hrM)]
  refine ⟨r,a,r,hr,ha,hr,?_,?_⟩
  · have he : a+r+r=r^2/M := by unfold a; ring
    rw [he]
    have he' : r*r/(r^2/M)=M := by field_simp
    rw [he']
    unfold M
    field_simp <;> ring
  · unfold r
    field_simp <;> norm_num

/-- Equal integer draw and marked counts implement every positive
combined-inverse-margin direction at the Poisson apex. Rounding the
remaining population has an error of smaller order than the local scale. -/
theorem hyper_recovery {m c : ℝ} (hm : 0<m) (hc : 0<c) (z : ℝ) :
    ∃ K N : ℝ→ℕ,
      (∀ᶠ s : ℝ in atTop, 0<K s ∧ K s+K s≤N s) ∧
      Tendsto (fun s : ℝ ↦ s*(2/(K s:ℝ))) atTop (𝓝 c) ∧
      Tendsto (fun s : ℝ ↦ s*((K s:ℝ)^2/((N s:ℝ)-2*K s+1)-m)) atTop (𝓝 z) := by
  let d := 2/c
  have hd : 0<d := by unfold d; positivity
  let K (s : ℝ) := Nat.ceil (d*s)
  let M (s : ℝ) := m+z/s
  let B (s : ℝ) := Nat.ceil ((K s:ℝ)^2/M s)
  let N (s : ℝ) := B s+2*K s
  have hK : Tendsto (fun s : ℝ ↦ (K s:ℝ)/s) atTop (𝓝 d) :=
    tendsto_nat_ceil_mul_div_atTop hd.le
  have hM : Tendsto M atTop (𝓝 m) := by
    have H : Tendsto (fun s : ℝ ↦ z/s) atTop (𝓝 0) := tendsto_const_nhds.div_atTop tendsto_id
    simpa [M] using tendsto_const_nhds.add H
  have hMp : ∀ᶠ s in atTop, 0<M s ∧ M s<2*m := by
    exact (hM.eventually (Ioo_mem_nhds hm (by linarith))).mono (fun _ h ↦ h)
  have hKs : ∀ᶠ s : ℝ in atTop, 0<K s ∧ d/2*s≤(K s:ℝ) := by
    filter_upwards [hK.eventually (Ioi_mem_nhds (show d/2<d by linarith)),
      eventually_gt_atTop (0:ℝ)] with s hs hs0
    have H := (lt_div_iff₀ hs0).mp hs
    exact ⟨by exact_mod_cast (show 0<(K s:ℝ) from (mul_pos (by positivity) hs0).trans H),H.le⟩
  refine ⟨K,N,?_,?_,?_⟩
  · filter_upwards [hKs] with s hs
    exact ⟨hs.1,by unfold N; omega⟩
  · have H := (hK.inv₀ hd.ne').const_mul 2
    have he : 2*d⁻¹=c := by unfold d; field_simp
    rw [he] at H
    refine H.congr' ?_
    filter_upwards [hKs,eventually_gt_atTop (0:ℝ)] with s hs hs0
    field_simp [show (K s:ℝ)≠0 by exact_mod_cast hs.1.ne',hs0.ne'] <;> ring
  · have hE : Tendsto (fun s : ℝ ↦ s*((K s:ℝ)^2/((N s:ℝ)-2*K s+1)-M s)) atTop (𝓝 0) := by
      have H : Tendsto (fun s : ℝ ↦ (32*m^2/d^2)/s) atTop (𝓝 0) := tendsto_const_nhds.div_atTop tendsto_id
      apply squeeze_zero_norm' ?_ H
      filter_upwards [hMp,hKs,eventually_gt_atTop (0:ℝ)] with s hMs hKs hs
      have hKp : 0<(K s:ℝ) := by exact_mod_cast hKs.1
      let x := (K s:ℝ)^2/M s
      have hx : 0<x := by unfold x; exact div_pos (pow_pos hKp 2) hMs.1
      have hB₁ : x≤B s := Nat.le_ceil _
      have hB₂ : (B s:ℝ)<x+1 := Nat.ceil_lt_add_one hx.le
      have hD : 0<(B s:ℝ)+1 := by positivity
      have he : (N s:ℝ)-2*K s+1=(B s:ℝ)+1 := by unfold N; push_cast; ring
      rw [he,Real.norm_eq_abs]
      have hneg : (K s:ℝ)^2/((B s:ℝ)+1)-M s≤0 := by
        apply sub_nonpos.mpr
        apply (div_le_iff₀ hD).mpr
        have H := (div_le_iff₀ hMs.1).mp hB₁
        nlinarith
      rw [abs_mul,abs_of_pos hs,abs_of_nonpos hneg]
      have hdiff : -((K s:ℝ)^2/((B s:ℝ)+1)-M s)≤2*(M s)^2/(K s:ℝ)^2 := by
        have hX : (K s:ℝ)^2=x*M s := by unfold x; field_simp [hMs.1.ne']
        have he' : -((K s:ℝ)^2/((B s:ℝ)+1)-M s)=M s*((B s:ℝ)+1-x)/((B s:ℝ)+1) := by
          rw [hX]; field_simp; ring
        rw [he']
        calc
          _ ≤ M s*2/((B s:ℝ)+1) := by
            apply div_le_div_of_nonneg_right _ hD.le
            exact mul_le_mul_of_nonneg_left (by linarith) hMs.1.le
          _ ≤ M s*2/x := div_le_div_of_nonneg_left (mul_nonneg hMs.1.le (by norm_num)) hx (by linarith)
          _ = _ := by unfold x; field_simp [hMs.1.ne',hKp.ne'] <;> ring
      calc
        _ ≤ s*(2*(M s)^2/(K s:ℝ)^2) := mul_le_mul_of_nonneg_left hdiff hs.le
        _ ≤ s*(8*m^2/(K s:ℝ)^2) := by
          apply mul_le_mul_of_nonneg_left _ hs.le
          apply div_le_div_of_nonneg_right _ (by positivity)
          nlinarith [sq_nonneg (M s),mul_nonneg (sub_nonneg.mpr hMs.2.le) (show 0≤2*m+M s by linarith [hMs.1])]
        _ ≤ s*(8*m^2/(d/2*s)^2) := by
          apply mul_le_mul_of_nonneg_left _ hs.le
          exact div_le_div_of_nonneg_left (by positivity) (by positivity)
            (pow_le_pow_left₀ (by positivity) hKs.2 2)
        _ = _ := by field_simp; ring
    have H := hE.add (tendsto_const_nhds (x:=z) (f:=atTop))
    rw [zero_add] at H
    refine H.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with s hs
    unfold M
    field_simp [hs.ne']; ring

#print axioms bnbinom_recovery
#print axioms hyper_recovery
end Asymptotics.Disc2PoissonMesh
end
