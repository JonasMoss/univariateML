module
public import Asymptotics.Families.BhattFreeUniformFace
public import Asymptotics.Families.BhattEnvelopes
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds

set_option linter.style.header false

public section
open Real Set Filter Topology UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattUniformLayer
open Asymptotics.Bhatt

/-- Local chart in physical endpoints. l and r are signed endpoint
displacements, not outward radii; tau is the scaled Gaussian width. -/
noncomputable def localParam (L R l r τ : ℝ) (n : ℕ) : Param :=
  ((R-L+(r-l)/n)/2,(L+R+(l+r)/n)/2,τ/n)

noncomputable def width (L R l r : ℝ) (n : ℕ) := R-L+(r-l)/n

theorem width_limit (L R l r : ℝ) :
    Tendsto (width L R l r) atTop (𝓝 (R-L)) := by
  have h := tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have H := (h.const_mul (r-l)).const_add (R-L)
  rw [mul_zero,add_zero] at H
  exact H.congr fun n ↦ by unfold width; simp [div_eq_mul_inv]

theorem local_domain_eventually {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ) :
    ∀ᶠ n : ℕ in atTop,localParam L R l r τ n∈domain := by
  filter_upwards [(width_limit L R l r).eventually (Ioi_mem_nhds (sub_pos.mpr hLR)),
    eventually_gt_atTop (0:ℕ)] with n hw hn
  change 0<width L R l r n/2 ∧ 0<τ/n
  exact ⟨by positivity [show 0<width L R l r n from hw],div_pos hτ (Nat.cast_pos.mpr hn)⟩

theorem local_density_exact {L R l r τ : ℝ} {n : ℕ} (hn : 0<n) (hτ : 0<τ) (x : ℝ) :
    density x (localParam L R l r τ n) =
      (Φ (((n:ℝ)*(x-L)-l)/τ)-Φ (((n:ℝ)*(x-R)-r)/τ))/width L R l r n := by
  have hN : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  unfold density localParam width
  have h1 : (x-(L+R+(l+r)/n)/2+(R-L+(r-l)/n)/2)/(τ/n) =
      ((n:ℝ)*(x-L)-l)/τ := by field_simp [hN,hτ.ne']; ring
  have h2 : (x-(L+R+(l+r)/n)/2-(R-L+(r-l)/n)/2)/(τ/n) =
      ((n:ℝ)*(x-R)-r)/τ := by field_simp [hN,hτ.ne']; ring
  rw [h1,h2]
  congr 1
  ring

/-- The actual left boundary layer has the Gaussian CDF profile. -/
theorem left_layer_limit {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ) (y : ℝ) :
    Tendsto (fun n : ℕ ↦ density (L+y/n) (localParam L R l r τ n))
      atTop (𝓝 (Φ ((y-l)/τ)/(R-L))) := by
  have h := (tendsto_natCast_atTop_atTop (R:=ℝ)).const_mul_atTop_of_neg (sub_neg.mpr hLR)
  have h' : Tendsto (fun n : ℕ ↦ ((n:ℝ)*(L-R)+y-r)/τ) atTop atBot := by
    have hh := (tendsto_atBot_add_const_right atTop (y-r) h).atBot_div_const hτ
    exact hh.congr fun n ↦ by ring
  have hCDF := cdf_atBot.comp h'
  have H := ((tendsto_const_nhds (x:=Φ ((y-l)/τ))).sub hCDF).div
    (width_limit L R l r) (sub_ne_zero.mpr hLR.ne')
  rw [sub_zero] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [local_density_exact hn hτ]
  have hN : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  simp only [Function.comp_apply]
  rw [show (n:ℝ)*(L+y/n-L)=y by field_simp [hN]; ring,
    show (n:ℝ)*(L+y/n-R)-r=(n:ℝ)*(L-R)+y-r by field_simp [hN]; ring]
  rfl

/-- The actual right layer has the complementary Gaussian CDF profile. -/
theorem right_layer_limit {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ) (y : ℝ) :
    Tendsto (fun n : ℕ ↦ density (R-y/n) (localParam L R l r τ n))
      atTop (𝓝 ((1-Φ ((-y-r)/τ))/(R-L))) := by
  have h := (tendsto_natCast_atTop_atTop (R:=ℝ)).const_mul_atTop (sub_pos.mpr hLR)
  have h' : Tendsto (fun n : ℕ ↦ ((n:ℝ)*(R-L)-y-l)/τ) atTop atTop := by
    have hh := (tendsto_atTop_add_const_right atTop (-y-l) h).atTop_div_const hτ
    exact hh.congr fun n ↦ by ring
  have hCDF := cdf_atTop.comp h'
  have H := (hCDF.sub (tendsto_const_nhds (x:=Φ ((-y-r)/τ)))).div
    (width_limit L R l r) (sub_ne_zero.mpr hLR.ne')
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [local_density_exact hn hτ]
  have hN : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  simp only [Function.comp_apply]
  rw [show (n:ℝ)*(R-y/n-R)=-y by field_simp [hN]; ring,
    show (n:ℝ)*(R-y/n-L)-l=(n:ℝ)*(R-L)-y-l by field_simp [hN]; ring]
  rfl

/-- The normalization drift across the entire sample, relative to the
uniform truth, depends only on endpoint width displacement. -/
theorem width_drift_limit {L R l r : ℝ} (hLR : L<R) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(log (R-L)-log (width L R l r n)))
      atTop (𝓝 (-(r-l)/(R-L))) := by
  have h := (Real.tendsto_mul_log_one_add_div_atTop ((r-l)/(R-L))).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  have H := h.neg
  rw [←neg_div] at H
  apply H.congr'
  filter_upwards [(width_limit L R l r).eventually (Ioi_mem_nhds (sub_pos.mpr hLR)),
    eventually_gt_atTop (0:ℕ)] with n hw hn
  have hw0 : 0<width L R l r n := hw
  have hw1 : 0<R-L := sub_pos.mpr hLR
  have he : 1+(r-l)/(R-L)/(n:ℝ)=width L R l r n/(R-L) := by
    unfold width
    field_simp [hw1.ne',Nat.cast_ne_zero.mpr hn.ne']
  simp only [Function.comp_apply]
  rw [he,log_div hw0.ne' hw1.ne']
  ring

/-- Quantitative separation of two edge penalties in the log mass.
The only interaction is the product of the two leaking tail masses. -/
theorem log_mass_separation {A B : ℝ} (hA : 0<A) (hB : 0<B)
    (hA1 : A≤1) (hB1 : B≤1) (hsmall : (1-A)*(1-B)≤A*B/2) :
    0≤log A+log B-log (A+B-1) ∧
    log A+log B-log (A+B-1)≤2*(1-A)*(1-B)/(A*B) := by
  have hAB : 0<A*B := mul_pos hA hB
  have hd : 0≤(1-A)*(1-B) := mul_nonneg (sub_nonneg.mpr hA1) (sub_nonneg.mpr hB1)
  have hm : A*B/2≤A+B-1 := by nlinarith
  have hm0 : 0<A+B-1 := lt_of_lt_of_le (by positivity) hm
  rw [←log_mul hA.ne' hB.ne',←log_div hAB.ne' hm0.ne']
  have hratio : 1≤A*B/(A+B-1) := (one_le_div hm0).mpr (by nlinarith)
  constructor
  · exact log_nonneg hratio
  · have h := log_le_sub_one_of_pos (div_pos hAB hm0)
    have he : A*B/(A+B-1)-1=(1-A)*(1-B)/(A+B-1) := by field_simp [hm0.ne']; ring
    rw [he] at h
    apply h.trans
    have H := div_le_div_of_nonneg_left hd (show 0<A*B/2 by positivity) hm
    refine H.trans_eq ?_
    ring

/-- Gaussian tail overlap decays faster than the sample-size factor
in the local smoothing chart. -/
theorem linear_gaussian_tail_vanish {k : ℝ} (hk : 0<k) (d : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*Φ (-(k*n+d))) atTop (𝓝 0) := by
  let y (n : ℕ) := k*n+d
  have hy : Tendsto y atTop atTop := tendsto_atTop_add_const_right atTop d
    ((tendsto_natCast_atTop_atTop (R:=ℝ)).const_mul_atTop hk)
  have hE : Tendsto (fun z : ℝ ↦ exp (-(z^2/2))) atTop (𝓝 0) := by
    have hh := (tendsto_id.atTop_pow₀ (by decide : (2:ℕ)≠0) :
      Tendsto (fun z : ℝ ↦ z^2) atTop atTop).atTop_mul_const (by norm_num : (0:ℝ)<1/2)
    simpa [Function.comp_def,div_eq_mul_inv] using tendsto_exp_neg_atTop_nhds_zero.comp hh
  have h := (mills.mul hE).comp hy
  have hT : Tendsto (fun n ↦ y n*Φ (-y n)) atTop (𝓝 0) := by
    simp only [mul_zero] at h
    refine h.congr fun n ↦ ?_
    simp only [Function.comp_apply]
    rw [show y n*exp ((y n)^2/2)*Φ (-y n)*exp (-((y n)^2/2))=
      (y n*Φ (-y n))*(exp ((y n)^2/2)*exp (-((y n)^2/2))) by ring,
      ←exp_add,add_neg_cancel,exp_zero,mul_one]
  have hN := (cdf_atBot.comp (tendsto_neg_atTop_atBot.comp hy))
  have H := (hT.sub (hN.const_mul d)).div_const k
  rw [mul_zero,sub_zero,zero_div] at H
  refine H.congr fun n ↦ ?_
  simp only [Function.comp_apply]
  change (y n*Φ (-y n)-d*Φ (-y n))/k=(n:ℝ)*Φ (-y n)
  unfold y
  field_simp [hk.ne']
  ring

noncomputable def leftMass (L l τ : ℝ) (n : ℕ) (x : ℝ) :=
  Φ (((n:ℝ)*(x-L)-l)/τ)

noncomputable def rightMass (R r τ : ℝ) (n : ℕ) (x : ℝ) :=
  1-Φ (((n:ℝ)*(x-R)-r)/τ)

noncomputable def overlap (L R l r τ : ℝ) (n : ℕ) :=
  Φ (-((R-L)/(2*τ)*(n:ℝ)+min (-l/τ) (r/τ)))

theorem overlap_bound {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ)
    (n : ℕ) {x : ℝ} (hx : x∈Icc L R) :
    (1-leftMass L l τ n x)*(1-rightMass R r τ n x)≤overlap L R l r τ n := by
  have hA : 0<leftMass L l τ n x := cdf_pos _
  have hB : 0<rightMass R r τ n x := sub_pos.mpr (cdf_lt_one _)
  have hA1 : leftMass L l τ n x≤1 := (cdf_lt_one _).le
  have hB1 : rightMass R r τ n x≤1 := by unfold rightMass; linarith [cdf_pos (((n:ℝ)*(x-R)-r)/τ)]
  by_cases h : (L+R)/2≤x
  · have h1 : 1-leftMass L l τ n x≤overlap L R l r τ n := by
      unfold leftMass overlap
      rw [←cdf_reflect]
      apply cdf_strictMono.monotone
      apply (le_of_mul_le_mul_right _ hτ)
      have hh := mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n : (0:ℝ)≤n)
      have hd := mul_le_mul_of_nonneg_right (min_le_left (-l/τ) (r/τ)) hτ.le
      have he : (-l/τ)*τ=-l := by field_simp
      rw [he] at hd
      field_simp [hτ.ne'] at *
      nlinarith
    have h2 : 1-rightMass R r τ n x≤1 := by linarith
    calc
      _ ≤ (1-leftMass L l τ n x)*1 := mul_le_mul_of_nonneg_left h2 (sub_nonneg.mpr hA1)
      _ ≤ _ := by rw [mul_one]; exact h1
  · have h1 : 1-rightMass R r τ n x≤overlap L R l r τ n := by
      unfold rightMass overlap
      rw [sub_sub_cancel]
      apply cdf_strictMono.monotone
      apply (div_le_iff₀ hτ).mpr
      have hh := mul_le_mul_of_nonneg_left (le_of_not_ge h) (Nat.cast_nonneg n : (0:ℝ)≤n)
      have hd := mul_le_mul_of_nonneg_right (min_le_right (-l/τ) (r/τ)) hτ.le
      have he : (r/τ)*τ=r := by field_simp
      rw [he] at hd
      field_simp [hτ.ne'] at *
      nlinarith
    have h2 : 1-leftMass L l τ n x≤1 := by linarith
    calc
      _ ≤ 1*(1-rightMass R r τ n x) := mul_le_mul_of_nonneg_right h2 (sub_nonneg.mpr hB1)
      _ ≤ _ := by rw [one_mul]; exact h1

/-- The two independent edge log-mass terms approximate the actual
whole-sample log mass with deterministic vanishing error at every
fixed physical local endpoint/smoothing displacement. -/
theorem whole_log_mass_separation {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ)
    (X : (n : ℕ)→Fin n→ℝ) (hX : ∀ n i,X n i∈Icc L R) :
    Tendsto (fun n : ℕ ↦ ∑ i : Fin n,
      (log (leftMass L l τ n (X n i)) + log (rightMass R r τ n (X n i)) -
        log (leftMass L l τ n (X n i)+rightMass R r τ n (X n i)-1)))
      atTop (𝓝 0) := by
  let c := Φ (-l/τ)*Φ (r/τ)
  have hc : 0<c := mul_pos (cdf_pos _) (cdf_pos _)
  have hO : Tendsto (fun n : ℕ ↦ (n:ℝ)*overlap L R l r τ n) atTop (𝓝 0) :=
    linear_gaussian_tail_vanish (div_pos (sub_pos.mpr hLR) (by positivity)) _
  have hsmall : Tendsto (overlap L R l r τ) atTop (𝓝 0) := by
    have h := (cdf_atBot.comp (tendsto_neg_atTop_atBot.comp
      (tendsto_atTop_add_const_right atTop (min (-l/τ) (r/τ))
        ((tendsto_natCast_atTop_atTop (R:=ℝ)).const_mul_atTop
          (div_pos (sub_pos.mpr hLR) (by positivity : 0<2*τ))))))
    exact h
  have hbound (n : ℕ) (i : Fin n) (hn : overlap L R l r τ n≤c/2) :
      let A := leftMass L l τ n (X n i)
      let B := rightMass R r τ n (X n i)
      0≤log A+log B-log (A+B-1) ∧
      log A+log B-log (A+B-1)≤2*overlap L R l r τ n/c := by
    dsimp only
    let A := leftMass L l τ n (X n i)
    let B := rightMass R r τ n (X n i)
    have hA : 0<A := cdf_pos _
    have hB : 0<B := sub_pos.mpr (cdf_lt_one _)
    have hA1 : A≤1 := (cdf_lt_one _).le
    have hB1 : B≤1 := by dsimp [B,rightMass]; linarith [cdf_pos (((n:ℝ)*(X n i-R)-r)/τ)]
    have hAc : Φ (-l/τ)≤A := by
      unfold A leftMass
      apply cdf_strictMono.monotone
      apply (div_le_div_iff_of_pos_right hτ).mpr
      linarith [mul_nonneg (Nat.cast_nonneg n : (0:ℝ)≤n) (sub_nonneg.mpr (hX n i).1)]
    have hBc : Φ (r/τ)≤B := by
      unfold B rightMass
      rw [←cdf_reflect]
      apply cdf_strictMono.monotone
      rw [←neg_div]
      apply (div_le_div_iff_of_pos_right hτ).mpr
      linarith [mul_nonpos_of_nonneg_of_nonpos (Nat.cast_nonneg n : (0:ℝ)≤n) (sub_nonpos.mpr (hX n i).2)]
    have hcAB : c≤A*B := mul_le_mul hAc hBc (cdf_pos _).le hA.le
    have hδ := overlap_bound (l:=l) (r:=r) hLR hτ n (hX n i)
    have hδ0 : 0≤(1-A)*(1-B) := mul_nonneg (sub_nonneg.mpr hA1) (sub_nonneg.mpr hB1)
    have hδ2 : (1-A)*(1-B)≤A*B/2 := by linarith
    obtain ⟨hl,hu⟩ := log_mass_separation hA hB hA1 hB1 hδ2
    refine ⟨hl,hu.trans ?_⟩
    have hOpos : 0≤overlap L R l r τ n := (cdf_pos _).le
    apply (div_le_div_of_nonneg_right _ (mul_pos hA hB).le).trans
      (div_le_div_of_nonneg_left (mul_nonneg (by norm_num : (0:ℝ)≤2) hOpos) hc hcAB)
    linarith
  have hu := (hO.const_mul 2).div_const c
  rw [mul_zero,zero_div] at hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
  · filter_upwards [hsmall.eventually (Iio_mem_nhds (show 0<c/2 by positivity))] with n hn
    exact Finset.sum_nonneg fun i _ ↦ (hbound n i hn.le).1
  · filter_upwards [hsmall.eventually (Iio_mem_nhds (show 0<c/2 by positivity))] with n hn
    calc
      _ ≤ ∑ _ : Fin n,2*overlap L R l r τ n/c := Finset.sum_le_sum fun i _ ↦ (hbound n i hn.le).2
      _ = _ := by simp; ring

/-- The local criterion differs from the two separate edge log-mass
sums by exactly the asymptotic width drift. Applies to every sequence
of data in the true uniform support, without stochastic restrictions
on its spacings. -/
theorem local_likelihood_drift {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ)
    (X : (n : ℕ)→Fin n→ℝ) (hX : ∀ n i,X n i∈Icc L R) :
    Tendsto (fun n : ℕ ↦
      (∑ i : Fin n, (fitLog (X n i) (localParam L R l r τ n)+log (R-L))) -
      ∑ i : Fin n,(log (leftMass L l τ n (X n i))+log (rightMass R r τ n (X n i))))
      atTop (𝓝 (-(r-l)/(R-L))) := by
  have H := (width_drift_limit (l:=l) (r:=r) hLR).sub
    (whole_log_mass_separation (l:=l) (r:=r) hLR hτ X hX)
  rw [sub_zero] at H
  apply H.congr'
  filter_upwards [local_domain_eventually (l:=l) (r:=r) hLR hτ,
    eventually_gt_atTop (0:ℕ)] with n hp hn
  have hw : 0<width L R l r n := by have h := hp.1; change 0<width L R l r n/2 at h; linarith
  have he (i : Fin n) :
      fitLog (X n i) (localParam L R l r τ n) =
      log (leftMass L l τ n (X n i)+rightMass R r τ n (X n i)-1)-log (width L R l r n) := by
    have hp' := density_pos hp (X n i)
    rw [local_density_exact hn hτ] at hp'
    have hnum := (div_pos_iff.mp hp').resolve_right (fun h ↦ hw.not_gt h.2) |>.1
    unfold fitLog
    rw [fitDensity_eq hp,local_density_exact hn hτ,
      log_div hnum.ne' hw.ne']
    congr 1
    unfold leftMass rightMass
    ring
  simp_rw [he,Finset.sum_add_distrib,Finset.sum_sub_distrib]
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Finset.sum_add_distrib]
  ring

#print axioms width_limit
#print axioms local_domain_eventually
#print axioms local_density_exact
#print axioms left_layer_limit
#print axioms right_layer_limit
#print axioms width_drift_limit
#print axioms log_mass_separation
#print axioms linear_gaussian_tail_vanish
#print axioms overlap_bound
#print axioms whole_log_mass_separation
#print axioms local_likelihood_drift

end Asymptotics.BhattUniformLayer
end
