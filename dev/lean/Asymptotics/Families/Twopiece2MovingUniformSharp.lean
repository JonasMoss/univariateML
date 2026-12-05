module
public import Asymptotics.Families.Twopiece2HeldUniformSharp
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformSharp
open GedUniformHeldMoments Twopiece2HeldUniformQuadratic Twopiece2HeldUniformSharp
set_option maxHeartbeats 400000 in
/-- Deterministic asymptotic maximizer comparison: the largest radial
observation has log-depth u, and the sample power sum at shape n is
bounded. The maximum lies at df*u/log(n) tending to one. -/
theorem sharp_profile {r0 R M ε σ : ℝ} (hr0 : 0<r0) (hR : r0≤R)
    (hM : 0<M) (hε : 0<ε) (hε1 : ε<1) (hσ : 0<σ) :
    ∀ᶠ n : ℕ in atTop, ∀ (x : Fin n → ℝ) (μ m u v : ℝ),
      r0≤(n:ℝ)*u → (n:ℝ)*u≤R →
      (∀ i, |x i-μ|/(sqrt 3*σ)≤exp (-u)) →
      (∃ i, exp (-u)≤|x i-m|/(sqrt 3*σ)) →
      (∑ i,(|x i-μ|/(sqrt 3*σ))^(n:ℝ))≤M →
      (n:ℝ)≤v →
      (∀ m' : ℝ, ∀ z≥1, UnivariateML.Ged.logLik z x (m',σ)≤UnivariateML.Ged.logLik v x (m,σ)) →
      (1-ε)*log n < v*u ∧ v*u < (1+ε)*log n := by
  let p := 1+ε
  let q := 1+ε/2
  have hpq : q<p := by dsimp [p,q]; linarith
  have hq : 1<q := by dsimp [q]; linarith
  have hp : 0<p := by linarith
  have hqpos : 0<q := by linarith
  have hRpos : 0<R := hr0.trans_le hR
  have hratio : K*q^2/p^2<K := by
    apply (div_lt_iff₀ (sq_pos_of_ne_zero hp.ne')).2
    exact mul_lt_mul_of_pos_left (pow_lt_pow_left₀ hpq hqpos.le (by norm_num : (2:ℕ)≠0)) K_pos
  obtain ⟨lo,hlo,hlo'⟩ := exists_between hratio
  have hlo0 : 0<lo := (by positivity [K_pos] : 0<K*q^2/p^2).trans hlo
  have hKhi : K<lo*p^2/q^2 := by
    apply (lt_div_iff₀ (sq_pos_of_ne_zero hqpos.ne')).2
    have h := (div_lt_iff₀ (sq_pos_of_ne_zero hp.ne')).mp hlo
    linarith
  obtain ⟨hi,hhi,hhi'⟩ := exists_between hKhi
  have hhi0 : 0<hi := K_pos.trans hhi
  let A := (lo-hi*q^2/p^2)/2
  have hA : 0<A := by
    dsimp [A]
    have h := (lt_div_iff₀ (sq_pos_of_ne_zero hqpos.ne')).mp hhi'
    have h' := (div_lt_iff₀ (sq_pos_of_ne_zero hp.ne')).2 h
    linarith
  obtain ⟨V,hV,hgain⟩ := gain_close hlo' hhi
  obtain ⟨W,hW,c,hc,C,hC,hwidth⟩ := large_shape_bounds
  have hloglim : Tendsto (fun n : ℕ ↦ log (n:ℝ)) atTop atTop :=
    tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hlim : Tendsto (fun n : ℕ ↦ (log (n:ℝ))^2/(n:ℝ)^(q-1)) atTop (𝓝 0) := by
    have h := (isLittleO_log_rpow_rpow_atTop 2 (by linarith : 0<q-1)).tendsto_div_nhds_zero
    simpa [rpow_natCast,Function.comp_def] using h.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hsmall : ∀ᶠ n : ℕ in atTop,
      C*M*exp R*q^2*((log (n:ℝ))^2/(n:ℝ)^(q-1)) < A*r0^2 :=
    by
      have h := hlim.const_mul (C*M*exp R*q^2)
      rw [mul_zero] at h
      exact h.eventually (Iio_mem_nhds (by positivity [hA]))
  have hpowlim : Tendsto (fun n : ℕ ↦ (n:ℝ)^ε) atTop atTop :=
    (tendsto_rpow_atTop hε).comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (1:ℕ),tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (max V W)),
    hloglim.eventually (eventually_gt_atTop (R/q)),hsmall,
    hpowlim.eventually (eventually_gt_atTop (hi/c))] with n hn hnVW hnlog hnsmall hnlarge
  have hn1 : 1<(n:ℝ) := by exact_mod_cast hn
  have hnpos : 0<(n:ℝ) := by linarith
  have hln : 0<log (n:ℝ) := log_pos hn1
  intro x μ m u v hu0 huR hx hex hsum hv hmax
  have hu : 0<u := by
    by_contra! h
    exact (not_lt_of_ge hu0) ((mul_nonpos_of_nonneg_of_nonpos hnpos.le h).trans_lt hr0)
  have hvpos : 0<v := hnpos.trans_le hv
  have hvV : V≤v := (le_max_left _ _).trans (hnVW.trans hv)
  have hvW : W≤v := (le_max_right _ _).trans (hnVW.trans hv)
  let v0 := q*log (n:ℝ)/u
  have hv0 : (n:ℝ)≤v0 := (le_div_iff₀ hu).2 (huR.trans (by
    have h := (div_lt_iff₀ hqpos).mp hnlog
    linarith))
  have hv0pos : 0<v0 := hnpos.trans_le hv0
  have hv0V : V≤v0 := (le_max_left _ _).trans (hnVW.trans hv0)
  have hv0W : W≤v0 := (le_max_right _ _).trans (hnVW.trans hv0)
  let r (i : Fin n) := |x i-μ|/(sqrt 3*σ)
  have hr (i : Fin n) : 0≤r i ∧ r i≤exp (-u) := ⟨by dsimp [r]; positivity,hx i⟩
  obtain ⟨i,hiMax⟩ := hex
  have hcost : exp (-v*u)≤∑ j : Fin n,(|x j-m|/(sqrt 3*σ))^v := by
    calc
      _ = (exp (-u))^v := by rw [← exp_mul]; congr 1; ring
      _ ≤ (|x i-m|/(sqrt 3*σ))^v := rpow_le_rpow (exp_pos _).le hiMax hvpos.le
      _ ≤ _ := Finset.single_le_sum
        (fun j _ ↦ rpow_nonneg (by positivity : 0≤|x j-m|/(sqrt 3*σ)) _) (Finset.mem_univ i)
  have hv0u : v0*u=q*log (n:ℝ) := by dsimp [v0]; field_simp [hu.ne']
  have hshift := sum_power_shift hu hv0 r hr hnpos
  have hS : (∑ j,r j^v0)≤M*exp R*(n:ℝ)^(-q) := by
    have hE : exp (-(v0-(n:ℝ))*u)≤exp R*(n:ℝ)^(-q) := by
      rw [rpow_def_of_pos hnpos,← exp_add]
      apply exp_le_exp.mpr
      nlinarith only [hv0u,huR]
    exact (hshift.trans (mul_le_mul_of_nonneg_left hsum (exp_pos _).le)).trans
      (by convert mul_le_mul_of_nonneg_right hE hM.le using 1 <;> ring)
  have hN : C*(∑ j,r j^v0) < A*(n:ℝ)/v0^2 := by
    have hs : C*(M*exp R*(n:ℝ)^(-q)) < A*r0^2/(q^2*(n:ℝ)*(log (n:ℝ))^2) := by
      apply (lt_div_iff₀ (by positivity : 0<q^2*(n:ℝ)*(log (n:ℝ))^2)).2
      have he : (n:ℝ)^(-q)*(n:ℝ)=((n:ℝ)^(q-1))⁻¹ := by
        calc
          _ = (n:ℝ)^(-q)*(n:ℝ)^(1:ℝ) := by rw [rpow_one]
          _ = _ := by rw [← rpow_add hnpos,← rpow_neg hnpos.le]; congr 1; ring
      rw [div_eq_mul_inv,← he] at hnsmall
      convert hnsmall using 1 <;> ring
    refine (mul_le_mul_of_nonneg_left hS hC.le).trans_lt (hs.trans_le ?_)
    have hh : r0^2≤((n:ℝ)*u)^2 := pow_le_pow_left₀ hr0.le hu0 2
    dsimp [v0]
    apply (div_le_div_iff₀ (by positivity) (by positivity)).2
    rw [div_pow]
    field_simp [hu.ne',hnpos.ne',hqpos.ne',hln.ne']
    nlinarith [mul_le_mul_of_nonneg_left hh (by positivity : 0≤A)]
  have hcontrast0 : (lo-A)*(n:ℝ)/v0^2 <
      UnivariateML.Ged.logLik v0 x (μ,σ)+(n:ℝ)*log (2*(sqrt 3*σ)) := by
    rw [held_contrast hv0pos hσ]
    have hg := mul_le_mul_of_nonneg_left (hgain v0 hv0V).1 hnpos.le
    have hsum0 : 0≤∑ j,r j^v0 := Finset.sum_nonneg fun j _ ↦ rpow_nonneg (hr j).1 _
    have hL := mul_le_mul_of_nonneg_right (hwidth v0 hv0W).2.2.2 hsum0
    change exp (-(v0*widthLog v0⁻¹))*(∑ j,r j^v0)≤_ at hL
    change _<_-(exp (-(v0*widthLog v0⁻¹))*(∑ j,r j^v0))
    linarith [show (n:ℝ)*(lo/v0^2) = lo*(n:ℝ)/v0^2 by ring,
      show (lo-A)*(n:ℝ)/v0^2=lo*(n:ℝ)/v0^2-A*(n:ℝ)/v0^2 by ring]
  have hcomp := hmax μ v0 (by linarith [hv0,hn1])
  have hloA : 0<lo-A := by
    dsimp [A]
    have hh : 0<hi*q^2/p^2 := by positivity
    linarith
  have hcompetitive : 0<UnivariateML.Ged.logLik v x (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ)) :=
    (by positivity : 0<(lo-A)*(n:ℝ)/v0^2).trans (hcontrast0.trans_le (add_le_add hcomp le_rfl))
  constructor
  · by_contra! h
    have hlow : (n:ℝ)^(-(1-ε))≤exp (-v*u) := by
      rw [rpow_def_of_pos hnpos]
      exact exp_le_exp.mpr (by linarith)
    have hgain' : (n:ℝ)*gain v⁻¹≤hi/n := by
      have h1 := mul_le_mul_of_nonneg_left (hgain v hvV).2 hnpos.le
      have hsq := pow_le_pow_left₀ hnpos.le hv 2
      have h2 := mul_le_mul_of_nonneg_left
        (div_le_div_of_nonneg_left hhi0.le (sq_pos_of_ne_zero hnpos.ne') hsq) hnpos.le
      refine (h1.trans h2).trans_eq ?_
      field_simp [hnpos.ne']
    have hpen : hi/n<c*(n:ℝ)^(-(1-ε)) := by
      apply (div_lt_iff₀ hnpos).2
      have he : (n:ℝ)^(-(1-ε))*(n:ℝ)=(n:ℝ)^ε := by
        calc
          _ = (n:ℝ)^(-(1-ε))*(n:ℝ)^(1:ℝ) := by rw [rpow_one]
          _ = _ := by rw [← rpow_add hnpos]; congr 1; ring
      rw [mul_assoc,he]
      simpa only [mul_comm] using (div_lt_iff₀ hc).mp hnlarge
    rw [held_contrast hvpos hσ] at hcompetitive
    have hs := mul_le_mul (hwidth v hvW).2.2.1 (hlow.trans hcost)
      (rpow_nonneg hnpos.le _) (exp_pos _).le
    change 0<(n:ℝ)*gain v⁻¹-exp (-(v*widthLog v⁻¹))*(∑ j : Fin n,(|x j-m|/(sqrt 3*σ))^v) at hcompetitive
    linarith
  · by_contra! h
    have hvrel : v0*q⁻¹*p≤v := by
      have hh : v0*q⁻¹*p*u=p*log (n:ℝ) := by
        rw [show v0*q⁻¹*p*u=v0*u*(q⁻¹*p) by ring,hv0u]
        field_simp [hqpos.ne']
      have h' : p*log (n:ℝ)≤v*u := h
      exact (le_of_mul_le_mul_right (by rwa [hh]) hu)
    have hratio : hi*(n:ℝ)/v^2 ≤ hi*q^2/p^2*((n:ℝ)/v0^2) := by
      have hsq := pow_le_pow_left₀ (show 0≤v0*q⁻¹*p by positivity) hvrel 2
      have h1 := div_le_div_of_nonneg_left (show 0≤hi*(n:ℝ) by positivity)
        (sq_pos_of_ne_zero (show v0*q⁻¹*p≠0 by positivity)) hsq
      refine h1.trans_eq ?_
      field_simp [hp.ne',hqpos.ne',hv0pos.ne']
    have hbound : UnivariateML.Ged.logLik v x (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))≤hi*(n:ℝ)/v^2 := by
      rw [held_contrast hvpos hσ]
      have hgain' := mul_le_mul_of_nonneg_left (hgain v hvV).2 hnpos.le
      have hpen : 0≤exp (-(v*widthLog v⁻¹))*(∑ i : Fin n,(|x i-m|/(sqrt 3*σ))^v) := by positivity
      linarith [show (n:ℝ)*(hi/v^2)=hi*(n:ℝ)/v^2 by ring]
    have hh : hi*q^2/p^2*((n:ℝ)/v0^2)<(lo-A)*(n:ℝ)/v0^2 := by
      have h := mul_lt_mul_of_pos_right (show hi*q^2/p^2<lo-A by dsimp [A] at hA ⊢; linarith only [hA])
        (by positivity : 0<(n:ℝ)/v0^2)
      convert h using 1 <;> ring
    exact (not_lt_of_ge (hcontrast0.le.trans (add_le_add hcomp le_rfl))) ((hbound.trans hratio).trans_lt hh)

end Asymptotics.Twopiece2MovingUniformSharp
