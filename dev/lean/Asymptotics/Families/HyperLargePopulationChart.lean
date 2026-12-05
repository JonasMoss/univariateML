module

public import Asymptotics.Families.HypergeometricCells3
public import Asymptotics.Families.NegHypergeometricCells2
import Mathlib.Analysis.Calculus.Deriv.Inv

set_option linter.style.header false

public section

open Real Set
namespace Asymptotics.HyperLargePopulationChart

/-- Hypergeometric adjacent odds, divided by the known binomial combinatorial
factor, in inverse-population and marked-fraction coordinates. -/
@[expose] noncomputable def odds (d j : ℕ) (p t : ℝ) :=
  (p-j*t)/(1-p-(d-j-1)*t)

theorem odds_face (d j : ℕ) (p : ℝ) : odds d j p 0 = p/(1-p) := by simp [odds]

theorem odds_actual {K N d j : ℕ} (hN : K+d≤N) (hj : j<d) (hK : j<K) :
    UnivariateML.Hypergeometric.mass K N d (j+1) /
      UnivariateML.Hypergeometric.mass K N d j =
      ((d:ℝ)-j)/((j:ℝ)+1) * odds d j ((K:ℝ)/N) (N:ℝ)⁻¹ := by
  have hNr : (0:ℝ)<N := by exact_mod_cast (show 0<N by omega)
  have hKr : (j:ℝ)<K := by exact_mod_cast hK
  have hdr : (j:ℝ)<d := by exact_mod_cast hj
  have hNr' : (K:ℝ)+d≤N := by exact_mod_cast hN
  have hden : 0<(N:ℝ)-K-d+j+1 := by linarith
  have hKN : K≤N := by omega
  have hdN : d≤N := by omega
  have hA : 0<(K.choose j:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hK.le)
  have hB : 0<((N-K).choose (d-j):ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hC : 0<(N.choose d:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hdN)
  have ha : (K.choose (j+1):ℝ)*(j+1)=(K.choose j:ℝ)*((K:ℝ)-j) := by
    have he := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq K j)
    push_cast [Nat.cast_sub hK.le] at he
    exact he
  have hb : ((N-K).choose (d-j):ℝ)*((d:ℝ)-j) =
      ((N-K).choose (d-(j+1)):ℝ)*((N:ℝ)-K-d+j+1) := by
    have he := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq (N-K) (d-(j+1)))
    rw [show d-(j+1)+1=d-j by omega] at he
    push_cast [Nat.cast_sub (show d-(j+1) ≤ N-K by omega),Nat.cast_sub hKN,
      Nat.cast_sub hj.le,Nat.cast_sub (show j+1≤d by omega)] at he
    linarith
  have hr : odds d j ((K:ℝ)/N) (N:ℝ)⁻¹ =
      ((K:ℝ)-j)/((N:ℝ)-K-d+j+1) := by
    unfold odds
    have he1 : (K:ℝ)/N-j*(N:ℝ)⁻¹=((K:ℝ)-j)/N := by field_simp
    have he2 : 1-(K:ℝ)/N-((d:ℝ)-j-1)*(N:ℝ)⁻¹=
        ((N:ℝ)-K-d+j+1)/N := by field_simp [hNr.ne']; ring
    rw [he1,he2]
    field_simp [hNr.ne',hden.ne']
  rw [hr,HypergeometricCells.mass_choose_all hKN hdN (by omega : j+1≤d),
    HypergeometricCells.mass_choose_all hKN hdN hj.le]
  field_simp [hA.ne',hB.ne',hC.ne',hden.ne']
  linear_combination ((N-K).choose (d-(j+1)):ℝ)*((N:ℝ)-K-d+j+1)*ha -
    (K.choose j:ℝ)*((K:ℝ)-j)*hb

theorem odds_direction (d j : ℕ) {p : ℝ} (hp : p<1) (u v : ℝ) :
    HasDerivAt (fun h : ℝ ↦ odds d j (p+h*u) (h*v))
      ( (u+(p*(d-1)-j)*v)/(1-p)^2 ) 0 := by
  have h1 := ((hasDerivAt_id (0:ℝ)).mul_const u).const_add p
  have h2 := (hasDerivAt_id (0:ℝ)).mul_const v
  have h3 := h1.sub (h2.const_mul (j:ℝ))
  have h4 := (h1.const_sub 1).sub (h2.const_mul ((d:ℝ)-j-1))
  convert h3.div h4 (by simp; linarith) using 1
  · funext h
    simp [odds]
  · simp
    ring

/-- With at least two draws the two odds derivatives distinguish both
coordinates. The binary experiment is an exact rank-one exception. -/
theorem odds_rank {d : ℕ} {p u v : ℝ} (hp : p<1)
    (h0 : (u+(p*(d-1)-0)*v)/(1-p)^2=0)
    (h1 : (u+(p*(d-1)-1)*v)/(1-p)^2=0) :
    u=0 ∧ v=0 := by
  have hn : (1-p)^2≠0 := by positivity
  have h0' := (div_eq_zero_iff.mp h0).resolve_right hn
  have h1' := (div_eq_zero_iff.mp h1).resolve_right hn
  have hv : v=0 := by linarith
  simp [hv] at h0'
  exact ⟨h0',hv⟩

/-- Stopped-draw odds in inverse marked-population and marked fraction
coordinates. The total-count offset is y, stopping count r. -/
@[expose] noncomputable def stoppedOdds (r y : ℕ) (p t : ℝ) :=
  (1-p-p*y*t)/(1-p*(r+y)*t)

theorem stoppedOdds_actual {r m n y : ℕ} (hr : 0<r) (hm : r≤m) (hy : y<n) :
    UnivariateML.NegHypergeometric.mass r m n (y+1) / UnivariateML.NegHypergeometric.mass r m n y =
      ((r:ℝ)+y)/((y:ℝ)+1) * stoppedOdds r y ((m:ℝ)/(m+n)) (m:ℝ)⁻¹ := by
  rw [NegHypergeometricCells.adjacent_mass_ratio hr hm hy]
  have hmR : (0:ℝ)<m := by exact_mod_cast (show 0<m by omega)
  have hmr : (r:ℝ)≤m := by exact_mod_cast hm
  have hyR : (y:ℝ)<n := by exact_mod_cast hy
  have hden : 0<(m:ℝ)+n-r-y := by linarith
  have hN : 0<(m:ℝ)+n := by positivity
  have he : stoppedOdds r y ((m:ℝ)/(m+n)) (m:ℝ)⁻¹ =
      ((n:ℝ)-y)/((m:ℝ)+n-r-y) := by
    unfold stoppedOdds
    have hnum : 1-(m:ℝ)/(m+n)-((m:ℝ)/(m+n))*y*(m:ℝ)⁻¹ =
        ((n:ℝ)-y)/(m+n) := by field_simp [hmR.ne',hN.ne'] <;> ring
    have hden' : 1-(m:ℝ)/(m+n)*(r+y)*(m:ℝ)⁻¹ =
        ((m:ℝ)+n-r-y)/(m+n) := by field_simp [hmR.ne',hN.ne'] <;> ring
    rw [hnum,hden']
    field_simp [hN.ne',hden.ne']
  rw [he]
  ring

theorem stoppedOdds_direction (r y : ℕ) (p u v : ℝ) :
    HasDerivAt (fun h : ℝ ↦ stoppedOdds r y (p+h*u) (h*v))
      (-u+p*((1-p)*r-p*y)*v) 0 := by
  have h1 := ((hasDerivAt_id (0:ℝ)).mul_const u).const_add p
  have h2 := (hasDerivAt_id (0:ℝ)).mul_const v
  have h3 := (h1.const_sub 1).sub ((h1.mul_const (y:ℝ)).mul h2)
  have h4 := (((h1.mul_const (r+y:ℝ)).mul h2).const_sub 1)
  convert h3.div h4 (by simp) using 1
  · funext h
    simp [stoppedOdds]
  · simp
    ring

theorem stoppedOdds_rank {r : ℕ} {p u v : ℝ} (hp : 0<p)
    (h0 : -u+p*((1-p)*r-p*0)*v=0)
    (h1 : -u+p*((1-p)*r-p*1)*v=0) :
    u=0 ∧ v=0 := by
  have hh : p^2*v=0 := by linear_combination h0-h1
  have hv := (mul_eq_zero.mp hh).resolve_left (pow_ne_zero 2 hp.ne')
  simp [hv] at h0
  exact ⟨h0,hv⟩

/-- Jointly growing margins: the natural mean-like coordinate is the
first ratio. Both inverse margins enter the linear correction with the
same sign; their product is a higher-order term. -/
@[expose] noncomputable def poissonStep (m u v : ℝ) (j : ℕ) :=
  m*(1-j*u)*(1-j*v)/(1+j*m*u*v)

theorem poissonStep_actual {K N d j : ℕ} (hN : K+d≤N) (hj : j<d) (hK : j<K) :
    ((j:ℝ)+1)*(UnivariateML.Hypergeometric.mass K N d (j+1) /
      UnivariateML.Hypergeometric.mass K N d j) =
      poissonStep ((K:ℝ)*d/((N:ℝ)-K-d+1)) (K:ℝ)⁻¹ (d:ℝ)⁻¹ j := by
  have hNr : (0:ℝ)<N := by exact_mod_cast (show 0<N by omega)
  have hKr : (0:ℝ)<K := by exact_mod_cast (show 0<K by omega)
  have hdr : (0:ℝ)<d := by exact_mod_cast (show 0<d by omega)
  have hN' : (K:ℝ)+d≤N := by exact_mod_cast hN
  have hB : 0<(N:ℝ)-K-d+1 := by linarith
  have hC : 0<(N:ℝ)-K-d+j+1 := by linarith [Nat.cast_nonneg (α:=ℝ) j]
  rw [odds_actual hN hj hK]
  unfold odds poissonStep
  have he1 : (K:ℝ)/N-j*(N:ℝ)⁻¹=((K:ℝ)-j)/N := by field_simp
  have he2 : 1-(K:ℝ)/N-((d:ℝ)-j-1)*(N:ℝ)⁻¹=
      ((N:ℝ)-K-d+j+1)/N := by field_simp [hNr.ne']; ring
  have he3 : 1+(j:ℝ)*((K:ℝ)*d/((N:ℝ)-K-d+1))*(K:ℝ)⁻¹*(d:ℝ)⁻¹=
      ((N:ℝ)-K-d+j+1)/((N:ℝ)-K-d+1) := by
    field_simp [hKr.ne',hdr.ne',hB.ne'] <;> ring
  rw [he1,he2,he3]
  field_simp [hNr.ne',hKr.ne',hdr.ne',hB.ne',hC.ne'] <;> ring

theorem poissonStep_direction (m z u v : ℝ) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ poissonStep (m+h*z) (h*u) (h*v) j)
      (z-(j:ℝ)*m*(u+v)) 0 := by
  have h1 := ((hasDerivAt_id (0:ℝ)).mul_const z).const_add m
  have h2 := (hasDerivAt_id (0:ℝ)).mul_const u
  have h3 := (hasDerivAt_id (0:ℝ)).mul_const v
  have h4 := (h2.const_mul (j:ℝ)).const_sub 1
  have h5 := (h3.const_mul (j:ℝ)).const_sub 1
  have h6 := ((((h1.const_mul (j:ℝ)).mul h2).mul h3)).const_add 1
  convert ((h1.mul h4).mul h5).div h6 (by simp) using 1
  · funext h
    simp [poissonStep]
  · simp
    ring

end Asymptotics.HyperLargePopulationChart
end
