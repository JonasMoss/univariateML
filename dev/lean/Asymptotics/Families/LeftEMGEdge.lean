module
public import Asymptotics.Families.EMGRegular
set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.LeftEMGEdge
open UnivariateML.SkewLSGaussian
open EMGRegular
noncomputable def edgeParam (m A t w N : ℝ) : Parameter :=
    WithLp.toLp 2 ![m+t/N,w/N,A]

theorem edgeParam_domain {m A t w N : ℝ} (hA : 0<A) (hw : 0<w) (hN : 0<N) :
    edgeParam m A t w N∈domain := ⟨div_pos hw hN,hA⟩

/-- Exact likelihood split at the translated exponential jump. The
moving-support correction is log Φ, not an exponential softplus. -/
theorem edge_split {m A t w N : ℝ} (hA : 0<A) (hw : 0<w) (hN : 0<N) (x : ℝ) :
    logDensity x (edgeParam m A t w N) =
      log A-A*(x-m)+A*t/N+(A*w/N)^2/2+
        log (Φ ((N*(x-m)-t)/w-A*w/N)) := by
  rw [logDensity_formula (edgeParam_domain hA hw hN)]
  change log A+(A*(w/N))^2/2-A*(x-(m+t/N))+
    log (Φ ((x-(m+t/N))/(w/N)-A*(w/N)))=_
  have h : (x-(m+t/N))/(w/N)-A*(w/N)=(N*(x-m)-t)/w-A*w/N := by
    field_simp [hw.ne',hN.ne']
    ring
  rw [h]
  ring

/-- At a fixed rescaled observation the leading log-density ratio
against the sharp exponential bulk has a finite Gaussian-CDF loss. -/
theorem contact_limit {m A t w : ℝ} (hA : 0<A) (hw : 0<w) (z : ℝ) :
    Tendsto (fun n : ℕ ↦
      logDensity (m+z/(n+1:ℝ)) (edgeParam m A t w (n+1:ℝ))-
        (log A-A*z/(n+1:ℝ))) atTop (𝓝 (log (Φ ((z-t)/w)))) := by
  let N (n : ℕ) : ℝ := n+1
  have hN (n : ℕ) : 0<N n := by dsimp [N]; positivity
  have htN : Tendsto N atTop atTop :=
    tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop
  have h0 := tendsto_inv_atTop_zero.comp htN
  have hshift : Tendsto (fun n : ℕ ↦ (z-t)/w-A*w/N n) atTop (𝓝 ((z-t)/w)) := by
    simpa [div_eq_mul_inv] using (h0.const_mul (A*w)).const_sub ((z-t)/w)
  have hlog : Tendsto (fun n : ℕ ↦ log (Φ ((z-t)/w-A*w/N n))) atTop
      (𝓝 (log (Φ ((z-t)/w)))) :=
    ((cdf_continuous.continuousAt.tendsto.comp hshift).log (cdf_pos _).ne')
  have H := (((h0.const_mul (A*t)).add (((h0.const_mul (A*w)).pow 2).div_const 2))).add hlog
  refine (show Tendsto (fun n : ℕ ↦ A*t*(N n)⁻¹+(A*w*(N n)⁻¹)^2/2+
      log (Φ ((z-t)/w-A*w/N n))) atTop (𝓝 (log (Φ ((z-t)/w)))) by simpa using H).congr ?_
  intro n
  change _ = logDensity (m+z/N n) (edgeParam m A t w (N n))-(log A-A*z/N n)
  rw [edge_split hA hw (hN n)]
  have h : N n*(m+z/N n-m)=z := by field_simp [(hN n).ne']; ring
  rw [h]
  ring

#print axioms contact_limit
end Asymptotics.LeftEMGEdge
