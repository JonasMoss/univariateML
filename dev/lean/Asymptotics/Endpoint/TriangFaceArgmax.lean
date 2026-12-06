module

public import Asymptotics.Endpoint.TriangFace
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Topology.Order.IntermediateValue

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

/-- Fixed-arrival profile in the physical n-scaled coordinates. Its
domain is u > -min y when S is nonempty. -/
@[expose] noncomputable def faceProfile {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    (d z u : ℝ) :=
  (z-u)/d+∑ j ∈ S,Real.log ((u+y j)/(u+z))

@[expose] noncomputable def faceProfileScore {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    (z u : ℝ) := ∑ j ∈ S,((u+y j)⁻¹-(u+z)⁻¹)

theorem faceProfile_deriv {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u : ℝ} (hy : ∀ j∈S,y j<z) (hu : ∀ j∈S,-y j<u) :
    HasDerivAt (faceProfile S y d z) (faceProfileScore S y z u-1/d) u := by
  have huz : 0<u+z := by
    obtain ⟨j,hj⟩ := hS
    linarith [hy j hj,hu j hj]
  have hterm (j : ι) (hj : j∈S) :
      HasDerivAt (fun t ↦ Real.log ((t+y j)/(t+z)))
        ((u+y j)⁻¹-(u+z)⁻¹) u := by
    have h1 : 0<u+y j := by linarith [hu j hj]
    have hD := (((hasDerivAt_id u).add_const (y j)).log h1.ne').sub
      (((hasDerivAt_id u).add_const z).log huz.ne')
    have hd : HasDerivAt (fun t ↦ Real.log (t+y j)-Real.log (t+z))
        ((u+y j)⁻¹-(u+z)⁻¹) u := by
      convert hD using 1
      · funext t
        rfl
      · simp [one_div]
    apply hd.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds (hu j hj),Ioi_mem_nhds (show -z<u by linarith)] with t ht htz
    change -y j<t at ht
    change -z<t at htz
    rw [Real.log_div (by linarith : t+y j≠0) (by linarith : t+z≠0)]
  have hlin := ((hasDerivAt_const u z).sub (hasDerivAt_id u)).div_const d
  have hsum := HasDerivAt.sum fun j hj ↦ hterm j hj
  convert hlin.add hsum using 1
  · funext t
    simp [faceProfile,Finset.sum_apply]
  · unfold faceProfileScore
    ring

/-- For every strictly ordered finite preceding-arrival configuration,
the positive-score root exists and is unique. -/
theorem faceProfile_root {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    ∃! u, (∀ j∈S,-y j<u) ∧ faceProfileScore S y z u=1/d := by
  classical
  obtain ⟨j,hj,hmin⟩ := Finset.exists_min_image S y hS
  let e := min (z-y j) d/4
  have hg : 0<z-y j := sub_pos.mpr (hy j hj)
  have he : 0<e := by dsimp [e]; positivity
  have heg : e≤z-y j := by
    have hh := min_le_left (z-y j) d
    dsimp [e]
    linarith
  have hed : e≤d/4 := by
    exact div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  let l := -y j+e
  let r := -y j+2*d*(S.card:ℝ)
  have hcard : 0<(S.card:ℝ) := Nat.cast_pos.mpr hS.card_pos
  have hl (i : ι) (hi : i∈S) : -y i<l := by
    dsimp [l]
    linarith [hmin i hi]
  have hr (i : ι) (hi : i∈S) : -y i<r := by
    dsimp [r]
    have hp := mul_pos (mul_pos (by norm_num : 0<(2:ℝ)) hd) hcard
    linarith [hmin i hi]
  have hnon (u : ℝ) (hu : ∀ i∈S,-y i<u) (i : ι) (hi : i∈S) :
      0≤(u+y i)⁻¹-(u+z)⁻¹ := by
    have h1 : 0<u+y i := by linarith [hu i hi]
    have h2 : 0<u+z := by linarith [hy i hi]
    exact sub_nonneg.mpr ((inv_le_inv₀ h2 h1).mpr (by linarith [hy i hi]))
  have hls : 1/d < faceProfileScore S y z l := by
    have hterm := Finset.single_le_sum (f := fun i ↦ (l+y i)⁻¹-(l+z)⁻¹)
      (hnon l hl) hj
    have heq1 : l+y j=e := by dsimp [l]; ring
    have heq2 : l+z≥2*e := by dsimp [l]; linarith
    have h1 : (l+z)⁻¹≤(2*e)⁻¹ :=
      (inv_le_inv₀ (by linarith) (by positivity)).mpr heq2
    have h2 : (2/d:ℝ)≤(2*e)⁻¹ := by
      rw [show (2/d:ℝ)=(d/2)⁻¹ by field_simp]
      exact (inv_le_inv₀ (by positivity) (by positivity)).mpr (by linarith)
    rw [heq1] at hterm
    have heq3 : e⁻¹=2*(2*e)⁻¹ := by field_simp
    rw [heq3] at hterm
    unfold faceProfileScore
    rw [show 2/d=2*(1/d) by ring] at h2
    linarith [div_pos (by norm_num : 0<(1:ℝ)) hd]
  have hrs : faceProfileScore S y z r<1/d := by
    have ht (i : ι) (hi : i∈S) : (r+y i)⁻¹-(r+z)⁻¹≤(2*d*(S.card:ℝ))⁻¹ := by
      have h1 : 0<r+y i := by linarith [hr i hi]
      have h2 : 0<r+z := by linarith [hr i hi,hy i hi]
      apply (sub_le_self _ (inv_nonneg.mpr h2.le)).trans
      apply (inv_le_inv₀ h1 (by positivity)).mpr
      dsimp [r]
      linarith [hmin i hi]
    have h := Finset.sum_le_sum ht
    rw [Finset.sum_const,nsmul_eq_mul] at h
    rw [show (S.card:ℝ)*(2*d*(S.card:ℝ))⁻¹=1/(2*d) by field_simp] at h
    unfold faceProfileScore
    have hp : 0<1/d := by positivity
    have he : 1/(2*d)=(1/d)/2 := by ring
    linarith
  have hlr : l≤r := by
    by_contra! h
    exact (not_lt_of_ge (profile_score_strict S hS y hy hr h).le) (hrs.trans hls)
  have hc : ContinuousOn (faceProfileScore S y z) (Icc l r) := by
    unfold faceProfileScore
    apply continuousOn_finsetSum
    intro i hi
    apply ContinuousOn.sub
    · exact (continuousOn_id.add continuousOn_const).inv₀ (fun u hu ↦ by change u+y i≠0; linarith [hl i hi,hu.1])
    · exact (continuousOn_id.add continuousOn_const).inv₀ (fun u hu ↦ by change u+z≠0; linarith [hl i hi,hu.1,hy i hi])
  obtain ⟨u,hu,hu'⟩ := intermediate_value_Icc' hlr hc ⟨hrs.le,hls.le⟩
  have huf (i : ι) (hi : i∈S) : -y i<u := (hl i hi).trans_le hu.1
  exact ⟨u,⟨huf,hu'⟩,fun v hv ↦ profile_root_unique S hS y hy hv.1 huf hv.2 hu'⟩

/-- At a nonempty fixed-arrival profile, the unique root strictly
dominates all other feasible upper endpoints. -/
theorem faceProfile_strict_max {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u v : ℝ} (hy : ∀ j∈S,y j<z)
    (hu : ∀ j∈S,-y j<u) (hv : ∀ j∈S,-y j<v)
    (hroot : faceProfileScore S y z u=1/d) (hne : v≠u) :
    faceProfile S y d z v<faceProfile S y d z u := by
  rcases lt_or_gt_of_ne hne with h | h
  · have hm : StrictMonoOn (faceProfile S y d z) (Icc v u) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
      · intro t ht
        exact (faceProfile_deriv S hS y hy (fun j hj ↦ (hv j hj).trans_le ht.1)).continuousAt.continuousWithinAt
      · intro t ht
        rw [interior_Icc] at ht
        have ht' (j : ι) (hj : j∈S) := (hv j hj).trans ht.1
        rw [(faceProfile_deriv S hS y (d:=d) hy ht').deriv]
        have hs := profile_score_strict S hS y hy ht' ht.2
        change faceProfileScore S y z u<faceProfileScore S y z t at hs
        linarith
    exact hm ⟨le_rfl,h.le⟩ ⟨h.le,le_rfl⟩ h
  · have hm : StrictAntiOn (faceProfile S y d z) (Icc u v) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      · intro t ht
        exact (faceProfile_deriv S hS y hy (fun j hj ↦ (hu j hj).trans_le ht.1)).continuousAt.continuousWithinAt
      · intro t ht
        rw [interior_Icc] at ht
        have ht' (j : ι) (hj : j∈S) := (hu j hj).trans ht.1
        rw [(faceProfile_deriv S hS y (d:=d) hy ht').deriv]
        have hs := profile_score_strict S hS y hy hu ht.1
        change faceProfileScore S y z t<faceProfileScore S y z u at hs
        linarith
    exact hm ⟨le_rfl,h.le⟩ ⟨h.le,le_rfl⟩ h

/-- Empty preceding-arrival profile: the unique optimal endpoint is
the sample maximum, with the peak convention at contact. -/
theorem faceProfile_first_strict {ι : Type*} (y : ι → ℝ) {d z u : ℝ}
    (hd : 0<d) (hu : -z<u) :
    faceProfile (∅ : Finset ι) y d z u < faceProfile ∅ y d z (-z) := by
  unfold faceProfile
  simp only [Finset.sum_empty,add_zero]
  exact div_lt_div_of_pos_right (by linarith) hd

theorem faceProfile_expanded {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z u : ℝ} (hy : ∀ j∈S,y j<z) (hu : ∀ j∈S,-y j<u) :
    faceProfile S y d z u=(z-u)/d+(∑ j∈S,Real.log (u+y j))-
      (S.card:ℝ)*Real.log (u+z) := by
  have huz : 0<u+z := by
    obtain ⟨j,hj⟩ := hS
    linarith [hy j hj,hu j hj]
  unfold faceProfile
  have he (j : ι) (hj : j∈S) : Real.log ((u+y j)/(u+z)) =
      Real.log (u+y j)-Real.log (u+z) :=
    Real.log_div (by linarith [hu j hj]) huz.ne'
  rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul]
  ring

/-- Between two proposed mode arrivals with the preceding arrivals held
fixed, the profile is strictly convex in the proposed mode coordinate. -/
theorem faceProfile_z_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d u z₁ z₂ p q : ℝ}
    (hy : ∀ j∈S,y j<z₁) (hu : ∀ j∈S,-y j<u)
    (hz : z₁<z₂) (hp : 0<p) (hq : 0<q) (hpq : p+q=1) :
    faceProfile S y d (p*z₁+q*z₂) u <
      p*faceProfile S y d z₁ u+q*faceProfile S y d z₂ u := by
  have hcard : 0<(S.card:ℝ) := Nat.cast_pos.mpr hS.card_pos
  have hmid : z₁<p*z₁+q*z₂ := by rw [show p=1-q by linarith]; nlinarith [mul_pos hq (sub_pos.mpr hz)]
  have hz₁ : 0<u+z₁ := by
    obtain ⟨j,hj⟩ := hS
    linarith [hy j hj,hu j hj]
  have hz₂ : 0<u+z₂ := by linarith
  have hc := strictConcaveOn_log_Ioi.2
    (show u+z₁∈Ioi (0:ℝ) from hz₁) (show u+z₂∈Ioi (0:ℝ) from hz₂)
    (show u+z₁≠u+z₂ by linarith) hp hq hpq
  simp only [smul_eq_mul] at hc
  have he : p*(u+z₁)+q*(u+z₂)=u+(p*z₁+q*z₂) := by rw [show p=1-q by linarith]; ring
  rw [he] at hc
  have hs := mul_lt_mul_of_pos_left hc hcard
  rw [faceProfile_expanded S hS y hy hu,
    faceProfile_expanded S hS y (fun j hj ↦ (hy j hj).trans hz) hu,
    faceProfile_expanded S hS y (fun j hj ↦ (hy j hj).trans hmid) hu]
  have he₁ : ((p*z₁+q*z₂)-u)/d=p*((z₁-u)/d)+q*((z₂-u)/d) := by
    rw [show p=1-q by linarith]
    ring
  have he₂ : (∑ j∈S, Real.log (u+y j)) =
      p*(∑ j∈S, Real.log (u+y j))+q*(∑ j∈S, Real.log (u+y j)) := by
    rw [← add_mul,hpq,one_mul]
  rw [he₁]
  nlinarith only [hs,he₂]

/-- A profile optimized over u is still strictly convex in a new arrival
with all earlier arrivals fixed. In particular it has at most two
intersections with any horizontal tie level. -/
theorem faceProfile_optimized_strict {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z₁ z₂ u₁ u₂ um p q : ℝ}
    (hy : ∀ j∈S,y j<z₁) (hz : z₁<z₂) (hp : 0<p) (hq : 0<q) (hpq : p+q=1)
    (hu₁ : ∀ j∈S,-y j<u₁) (hu₂ : ∀ j∈S,-y j<u₂)
    (hum : ∀ j∈S,-y j<um)
    (hroot₁ : faceProfileScore S y z₁ u₁=1/d)
    (hroot₂ : faceProfileScore S y z₂ u₂=1/d) :
    faceProfile S y d (p*z₁+q*z₂) um <
      p*faceProfile S y d z₁ u₁+q*faceProfile S y d z₂ u₂ := by
  have h1 : faceProfile S y d z₁ um≤faceProfile S y d z₁ u₁ := by
    by_cases h : um=u₁
    · rw [h]
    · exact (faceProfile_strict_max S hS y hy hu₁ hum hroot₁ h).le
  have h2 : faceProfile S y d z₂ um≤faceProfile S y d z₂ u₂ := by
    by_cases h : um=u₂
    · rw [h]
    · exact (faceProfile_strict_max S hS y (fun j hj ↦ (hy j hj).trans hz)
        hu₂ hum hroot₂ h).le
  exact (faceProfile_z_strict S hS y hy hum hz hp hq hpq).trans_le
    (add_le_add (mul_le_mul_of_nonneg_left h1 hp.le) (mul_le_mul_of_nonneg_left h2 hq.le))

theorem faceProfile_no_three_ties {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z₁ z₂ z₃ u₁ u₂ u₃ H : ℝ}
    (hy : ∀ j∈S,y j<z₁) (h12 : z₁<z₂) (h23 : z₂<z₃)
    (hu₁ : ∀ j∈S,-y j<u₁) (hu₂ : ∀ j∈S,-y j<u₂)
    (hu₃ : ∀ j∈S,-y j<u₃)
    (hr₁ : faceProfileScore S y z₁ u₁=1/d)
    (hr₃ : faceProfileScore S y z₃ u₃=1/d)
    (h₁ : faceProfile S y d z₁ u₁=H)
    (h₂ : faceProfile S y d z₂ u₂=H)
    (h₃ : faceProfile S y d z₃ u₃=H) : False := by
  let p := (z₃-z₂)/(z₃-z₁)
  let q := (z₂-z₁)/(z₃-z₁)
  have hd : 0<z₃-z₁ := sub_pos.mpr (h12.trans h23)
  have hp : 0<p := div_pos (sub_pos.mpr h23) hd
  have hq : 0<q := div_pos (sub_pos.mpr h12) hd
  have hpq : p+q=1 := by dsimp [p,q]; field_simp; ring
  have he : p*z₁+q*z₃=z₂ := by dsimp [p,q]; field_simp; ring
  have h := faceProfile_optimized_strict S hS y hy (h12.trans h23) hp hq hpq
    hu₁ hu₃ hu₂ hr₁ hr₃
  rw [he,h₁,h₂,h₃,← add_mul,hpq,one_mul] at h
  exact (lt_irrefl _ h)

/-- At fixed endpoints, if the two mode perturbations do not cross this
observation, the density has a strict log-convex midpoint. -/
theorem mode_midpoint_density {a b c x e : ℝ} (he : 0<e)
    (ha : a<c-e) (hb : c+e<b) (hx : a<x ∧ x<b)
    (hside : x<c-e ∨ c+e<x) :
    density (a,b,c) x*density (a,b,c) x <
      density (a,b,c-e) x*density (a,b,c+e) x := by
  have hac : a<c := by linarith
  have hcb : c<b := by linarith
  have ha' : a<c+e := by linarith
  have hb' : c-e<b := by linarith
  rcases hside with h | h
  · rw [density_left (p := (a,b,c)) hac hcb hx.1.le (by linarith : x≤c),
      density_left (p := (a,b,c-e)) ha hb' hx.1.le h.le,
      density_left (p := (a,b,c+e)) ha' hb hx.1.le (by linarith : x≤c+e)]
    unfold leftSlope
    let F := (2*(x-a)/(b-a))^2
    have hF : 0<F := by
      dsimp [F]
      exact sq_pos_of_pos (div_pos (mul_pos (by norm_num) (sub_pos.mpr hx.1)) (sub_pos.mpr (hac.trans hcb)))
    have h1 : 0<(c-e-a)*(c+e-a) := mul_pos (by linarith) (by linarith)
    have h2 : (c-e-a)*(c+e-a)<(c-a)^2 := by nlinarith [sq_pos_of_pos he]
    have hlt := div_lt_div_of_pos_left hF h1 h2
    convert hlt using 1
    · dsimp [F]
      field_simp
      <;> ring
    · dsimp [F]
      field_simp
      <;> ring
  · rw [density_right (p := (a,b,c)) hac hcb (by linarith : c≤x) hx.2.le,
      density_right (p := (a,b,c-e)) ha hb' (by linarith : c-e≤x) hx.2.le,
      density_right (p := (a,b,c+e)) ha' hb h.le hx.2.le]
    unfold rightSlope
    let F := (2*(b-x)/(b-a))^2
    have hF : 0<F := by
      dsimp [F]
      exact sq_pos_of_pos (div_pos (mul_pos (by norm_num) (sub_pos.mpr hx.2)) (sub_pos.mpr (hac.trans hcb)))
    have h1 : 0<(b-(c-e))*(b-(c+e)) := mul_pos (by linarith) (by linarith)
    have h2 : (b-(c-e))*(b-(c+e))<(b-c)^2 := by nlinarith [sq_pos_of_pos he]
    have hlt := div_lt_div_of_pos_left hF h1 h2
    convert hlt using 1
    · dsimp [F]
      field_simp
      <;> ring
    · dsimp [F]
      field_simp
      <;> ring

/-- Every positive interior-mode maximizer (not merely a selected one)
has an observed mode. This is needed to transfer the discrete profile
index and the collision atom, not just the coordinate limit. -/
theorem interior_mode_observed {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c<b) (x : Fin n → ℝ)
    (hx : ∀ i,a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    ∃ i, x i=c := by
  by_contra! hno
  have hnear : ∀ᶠ t : ℝ in 𝓝 c, a<t ∧ t<b ∧
      ∀ i : Fin n, (x i<c → x i<t) ∧ (c<x i → t<x i) := by
    have hside : ∀ᶠ t : ℝ in 𝓝 c, ∀ i : Fin n,
        (x i<c → x i<t) ∧ (c<x i → t<x i) := by
      apply eventually_all.mpr
      intro i
      rcases lt_or_gt_of_ne (hno i) with h | h
      · filter_upwards [Ioi_mem_nhds h] with t ht
        exact ⟨fun _ ↦ ht,fun hn ↦ (not_lt_of_ge h.le hn).elim⟩
      · filter_upwards [Iio_mem_nhds h] with t ht
        exact ⟨fun hn ↦ (not_lt_of_ge h.le hn).elim,fun _ ↦ ht⟩
    filter_upwards [Ioi_mem_nhds ha,Iio_mem_nhds hb,hside] with t ht ht' hs
    exact ⟨ht,ht',hs⟩
  obtain ⟨δ,hδ,hδnear⟩ := Metric.eventually_nhds_iff.mp hnear
  let e := δ/2
  have he : 0<e := by positivity
  have hleft := hδnear (show dist (c-e) c<δ by
    rw [Real.dist_eq,show c-e-c= -e by ring,abs_neg,abs_of_pos he]
    dsimp [e]
    linarith)
  have hright := hδnear (show dist (c+e) c<δ by
    rw [Real.dist_eq,show c+e-c=e by ring,abs_of_pos he]
    dsimp [e]
    linarith)
  have hside (i : Fin n) : x i<c-e ∨ c+e<x i := by
    rcases lt_or_gt_of_ne (hno i) with h | h
    · exact Or.inl ((hleft.2.2 i).1 h)
    · exact Or.inr ((hright.2.2 i).2 h)
  have hpos (i : Fin n) : 0<density (a,b,c) (x i) :=
    interior_density_positive ha hb (hx i).1 (hx i).2
  have hlt (i : Fin n) := mode_midpoint_density he hleft.1 hright.2.1 (hx i) (hside i)
  have hprod : likelihood x (a,b,c)*likelihood x (a,b,c) <
      likelihood x (a,b,c-e)*likelihood x (a,b,c+e) := by
    unfold likelihood
    rw [← Finset.prod_mul_distrib,← Finset.prod_mul_distrib]
    apply Finset.prod_lt_prod₀
    · intro i _
      exact mul_pos (hpos i) (hpos i)
    · exact fun i _ ↦ (hlt i).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,hlt _⟩
  have hml := hm (show (a,b,c-e)∈domain from ⟨ha.trans hb,hleft.1.le,hleft.2.1.le⟩)
  have hmr := hm (show (a,b,c+e)∈domain from ⟨ha.trans hb,hright.1.le,hright.2.1.le⟩)
  have hq : 0≤likelihood x (a,b,c) := (Finset.prod_pos fun i _ ↦ hpos i).le
  have hl : 0≤likelihood x (a,b,c-e) := by
    unfold likelihood
    exact Finset.prod_nonneg fun i _ ↦ (density_bounds (p := (a,b,c-e))
      ⟨ha.trans hb,hleft.1.le,hleft.2.1.le⟩ (x i)).1
  have hr : 0≤likelihood x (a,b,c+e) := by
    unfold likelihood
    exact Finset.prod_nonneg fun i _ ↦ (density_bounds (p := (a,b,c+e))
      ⟨ha.trans hb,hright.1.le,hright.2.1.le⟩ (x i)).1
  exact (not_lt_of_ge (mul_le_mul hml hmr hr hq)) hprod

/-- At a positive fit on the right half of the parameter space the
collision atom is exactly the sample maximum mode. -/
theorem face_atom_iff_max_mode {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c≤b) (x : Fin n → ℝ)
    (hpos : 0<likelihood x (a,b,c)) (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    c=b ↔ ((∃ i,x i=c) ∧ ∀ i,x i≤c) := by
  have hx := feasible_left_strict ha hb hpos
  constructor
  · intro h
    subst c
    exact ⟨face_at_sample_max hn ha x hx hm,fun i ↦ (hx i).2⟩
  · intro h
    by_contra! hne
    have hcb := lt_of_le_of_ne hb hne
    exact (not_lt_of_ge (hm (show (a,c,c)∈domain from ⟨ha,ha.le,le_rfl⟩)))
      (upper_shrink_likelihood hn x ha hcb (fun i ↦ ⟨(hx i).1,h.2 i⟩))

/-- A uniform first-order log remainder at the edge scale. -/
theorem face_log_remainder {t : ℝ} (ht : |t|≤1/2) :
    |Real.log (1+t)-t|≤2*|t|^2 := by
  have h := Real.abs_log_sub_add_sum_range_le (x := -t)
    (by rw [abs_neg]; linarith) 1
  simp only [Finset.sum_range_one,Nat.cast_zero,zero_add,pow_one,div_one,abs_neg] at h
  rw [show 1- -t=1+t by ring,add_comm (-t),← sub_eq_add_neg] at h
  norm_num at h
  apply h.trans
  rw [show (2:ℝ)*|t|^2=|t|^2*(2:ℝ) by ring]
  apply (div_le_iff₀ (show 0<1-|t| by linarith)).mpr
  rw [sq_abs]
  nlinarith [mul_nonneg (sq_nonneg t) (show 0≤1-2*|t| by linarith)]

/-- The local drift formula remains valid along any converging bounded
sequence of scaled shifts (including sequences which cross zero). -/
theorem face_scaled_log_limit {x : ℕ → ℝ} {z : ℝ} (hx : Tendsto x atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*Real.log (1+x n/(n:ℝ))) atTop (𝓝 z) := by
  let K := |z|+1
  have hK : 0<K := by dsimp [K]; positivity
  have hxK : ∀ᶠ n in atTop, |x n|≤K := by
    have h := hx.abs.eventually (Iio_mem_nhds (show |z|<K by dsimp [K]; linarith))
    exact h.mono fun n hn ↦ hn.le
  have hnInf := tendsto_natCast_atTop_atTop (R := ℝ)
  have hlim : Tendsto (fun n : ℕ ↦ 2*K^2/(n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using hnInf.inv_tendsto_atTop.const_mul (2*K^2)
  have herr : Tendsto (fun n : ℕ ↦ (n:ℝ)*Real.log (1+x n/(n:ℝ))-x n) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.2
    simp only [sub_zero,Real.norm_eq_abs]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ abs_nonneg _) ?_
    filter_upwards [hxK,eventually_gt_atTop (0:ℕ),hnInf.eventually (eventually_ge_atTop (2*K))] with n hxn hn hnK
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hsmall : |x n/(n:ℝ)|≤1/2 := by
      rw [abs_div,abs_of_pos hn']
      exact (div_le_iff₀ hn').mpr (by linarith)
    have h := face_log_remainder hsmall
    have h' := mul_le_mul_of_nonneg_left h hn'.le
    rw [show (n:ℝ)*Real.log (1+x n/(n:ℝ))-x n =
      (n:ℝ)*(Real.log (1+x n/(n:ℝ))-x n/(n:ℝ)) by field_simp] 
    rw [abs_mul,abs_of_pos hn']
    apply h'.trans
    rw [abs_div,abs_of_pos hn',div_pow]
    have hh : |x n|^2≤K^2 := by
      exact pow_le_pow_left₀ (abs_nonneg _) hxn 2
    have hhh := div_le_div_of_nonneg_right hh (sq_nonneg (n:ℝ))
    have hhhh := mul_le_mul_of_nonneg_left hhh (show 0≤(n:ℝ)*2 by positivity)
    convert hhhh using 1 <;> field_simp
  have h := herr.add hx
  simpa only [zero_add,sub_add_cancel] using h

/-- Log-likelihood ratio expression at the finite-sample right window.
The indices in S are exactly the observations strictly above the
candidate mode, so at a first candidate S is empty. -/
@[expose] noncomputable def faceLocal {ι : Type*} (S : Finset ι)
    (y : ι → ℝ) (d u v : ℝ) (n : ℕ) :=
  -(n:ℝ)*Real.log (1+(u/d)/(n:ℝ))-(n:ℝ)*Real.log (1+(-v/d)/(n:ℝ))+
    (∑ j∈S, Real.log ((u+y j)/(u+v)))+
    ∑ j∈S,Real.log ((d-v/(n:ℝ))/(d-y j/(n:ℝ)))

/-- Sequential version of local uniform convergence on compact feasible
fixed-arrival profiles. It allows the fitted lower endpoint to vary. -/
theorem faceLocal_tendsto {ι : Type*} (S : Finset ι)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hfeas : ∀ j∈S,0<U+Y j ∧ 0<U+V) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n)
      atTop (𝓝 (faceProfile S Y D V U)) := by
  have hdu := hu.div hd hD.ne'
  have hdv := hv.neg.div hd hD.ne'
  have hL := (face_scaled_log_limit hdu).neg.sub (face_scaled_log_limit hdv)
  have hsum : Tendsto (fun n ↦ ∑ j∈S,Real.log ((u n+y n j)/(u n+v n)))
      atTop (𝓝 (∑ j∈S,Real.log ((U+Y j)/(U+V)))) := by
    apply tendsto_finsetSum
    intro j hj
    have h := (hu.add (hy j hj)).div (hu.add hv) (hfeas j hj).2.ne'
    exact (Real.continuousAt_log (div_pos (hfeas j hj).1 (hfeas j hj).2).ne').tendsto.comp h
  have hn := tendsto_natCast_atTop_atTop (R := ℝ)
  have hcorr : Tendsto (fun n ↦ ∑ j∈S,Real.log ((d n-v n/(n:ℝ))/(d n-y n j/(n:ℝ))))
      atTop (𝓝 (∑ j∈S,Real.log (D/D))) := by
    apply tendsto_finsetSum
    intro j hj
    have h1 := hd.sub (hv.mul hn.inv_tendsto_atTop)
    have h2 := hd.sub ((hy j hj).mul hn.inv_tendsto_atTop)
    have h1' : Tendsto (fun n ↦ d n-v n/(n:ℝ)) atTop (𝓝 D) := by
      simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h1
    have h2' : Tendsto (fun n ↦ d n-y n j/(n:ℝ)) atTop (𝓝 D) := by
      simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h2
    have h : Tendsto (fun n ↦ (d n-v n/(n:ℝ))/(d n-y n j/(n:ℝ))) atTop (𝓝 (D/D)) :=
      h1'.div h2' hD.ne' 
    exact (Real.continuousAt_log (div_pos hD hD).ne').tendsto.comp h
  rw [div_self hD.ne',Real.log_one,Finset.sum_const_zero] at hcorr
  have h := (hL.add hsum).add hcorr
  have he : -(U/D)-(-V/D)=(V-U)/D := by ring
  rw [he,add_zero] at h
  simpa only [faceLocal,faceProfile,neg_mul,Pi.neg_apply,Pi.sub_apply,Pi.add_apply,Pi.div_apply] using h

/-- The finite-window criterion excludes the infeasible wall for all
nonfirst modes. This is the nonuniform part of the local likelihood
limit, where the first log factor diverges downwards. -/
theorem faceLocal_wall {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {j₀ : ι} (hj₀ : j₀∈S) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hwall : U+Y j₀=0) (hgap : 0<U+V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n) atTop atBot := by
  have hdu := hu.div hd hD.ne'
  have hdv := hv.neg.div hd hD.ne'
  have hL := (face_scaled_log_limit hdu).neg.sub (face_scaled_log_limit hdv)
  have hn := tendsto_natCast_atTop_atTop (R := ℝ)
  have hcorr : Tendsto (fun n ↦ ∑ j∈S,Real.log ((d n-v n/(n:ℝ))/(d n-y n j/(n:ℝ))))
      atTop (𝓝 0) := by
    have hC (j : ι) (hj : j∈S) :
      Tendsto (fun n ↦ Real.log ((d n-v n/(n:ℝ))/(d n-y n j/(n:ℝ)))) atTop (𝓝 0) := by
      have h1 := hd.sub (hv.mul hn.inv_tendsto_atTop)
      have h2 := hd.sub ((hy j hj).mul hn.inv_tendsto_atTop)
      have h1' : Tendsto (fun n ↦ d n-v n/(n:ℝ)) atTop (𝓝 D) := by
        simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h1
      have h2' : Tendsto (fun n ↦ d n-y n j/(n:ℝ)) atTop (𝓝 D) := by
        simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h2
      have h := h1'.div h2' hD.ne'
      rw [div_self hD.ne'] at h
      simpa only [Function.comp_def,Pi.div_apply,Real.log_one] using (Real.continuousAt_log (by norm_num : (1:ℝ)≠0)).tendsto.comp h
    simpa using tendsto_finsetSum S hC
  have hsmooth := hL.add hcorr
  have he : -(U/D)-(-V/D)+0=(V-U)/D := by ring
  rw [he] at hsmooth
  have hratio0 : Tendsto (fun n ↦ (u n+y n j₀)/(u n+v n)) atTop (𝓝 0) := by
    have hh := (hu.add (hy j₀ hj₀)).div (hu.add hv) hgap.ne'
    rw [hwall,zero_div] at hh
    convert hh using 1
  have hratio : Tendsto (fun n ↦ (u n+y n j₀)/(u n+v n)) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨hratio0,?_⟩
    filter_upwards [hfeas] with n hfn
    have hh := hfn j₀ hj₀
    exact div_pos hh.1 (by linarith [hh.1,hh.2])
  have hdiv := Real.tendsto_log_nhdsGT_zero.comp hratio
  apply tendsto_atBot.mpr
  intro B
  filter_upwards [hfeas,hsmooth.eventually (Iio_mem_nhds (show (V-U)/D<(V-U)/D+1 by linarith)),
      hdiv.eventually (eventually_le_atBot (B-((V-U)/D+1)))] with n hf hs hbot
  have hsum : (∑ j∈S,Real.log ((u n+y n j)/(u n+v n)))≤
       Real.log ((u n+y n j₀)/(u n+v n)) := by
    have hden : 0<u n+v n := by linarith [(hf j₀ hj₀).1,(hf j₀ hj₀).2]
    have hnon (j : ι) (hj : j∈S.erase j₀) : Real.log ((u n+y n j)/(u n+v n))≤0 := by
      have h := hf j (Finset.mem_of_mem_erase hj)
      apply Real.log_nonpos (div_nonneg h.1.le hden.le)
      exact (div_le_one₀ hden).mpr (by linarith [h.2])
    have hh := Finset.sum_erase_add S (fun j ↦ Real.log ((u n+y n j)/(u n+v n))) hj₀
    rw [← hh]
    exact add_le_of_nonpos_left (Finset.sum_nonpos hnon)
  change -( (n:ℝ)*Real.log (1+(u n/d n)/(n:ℝ))) -
    (n:ℝ)*Real.log (1+(-v n/d n)/(n:ℝ)) +
    (∑ j∈S,Real.log ((d n-v n/(n:ℝ))/(d n-y n j/(n:ℝ)))) < (V-U)/D+1 at hs
  change Real.log ((u n+y n j₀)/(u n+v n))≤B-((V-U)/D+1) at hbot
  unfold faceLocal
  linarith only [hs,hbot,hsum]

/-- Strict finite-candidate separation transfers the winning profile
index eventually, not merely the fitted coordinates. -/
theorem finite_profile_winner_stable {ι : Type*} [Fintype ι]
    (H : ℕ → ι → ℝ) (L : ι → ℝ) (k : ℕ → ι) (k₀ : ι)
    (hlim : ∀ j,Tendsto (fun n ↦ H n j) atTop (𝓝 (L j)))
    (huniq : ∀ j, j≠k₀ → L j<L k₀)
    (hmax : ∀ᶠ n in atTop, ∀ j,H n j≤H n (k n)) :
    ∀ᶠ n in atTop,k n=k₀ := by
  have hgap : ∀ᶠ n in atTop, ∀ j, j≠k₀ → H n j<H n k₀ := by
    apply eventually_all.mpr
    intro j
    by_cases h : j=k₀
    · exact Eventually.of_forall fun _ h' ↦ (h' h).elim
    · exact (Filter.Tendsto.eventually_lt (hlim j) (hlim k₀) (huniq j h)).mono fun _ hn _ ↦ hn
  filter_upwards [hgap,hmax] with n hg hm
  by_contra h
  exact (not_lt_of_ge (hm k₀)) (hg (k n) h)

/-- Every finite limit point of competitive upper-endpoint fits for a
nonfirst fixed-arrival profile is the unique Poisson profile root.
The only inputs beyond the array convergence are feasibility and the
actual maximizer comparisons against fixed feasible upper shifts. -/
theorem faceLocal_profile_limit {ι : Type*} [DecidableEq ι] (S : Finset ι)
    (hS : S.Nonempty) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ j∈S,Y j<V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n)
    (hcomp : ∀ w : ℝ, (∀ j∈S,-Y j<w) → ∀ᶠ n in atTop,
      faceLocal S (y n) (d n) w (v n) n≤faceLocal S (y n) (d n) (u n) (v n) n) :
    (∀ j∈S,-Y j<U) ∧ faceProfileScore S Y V U=1/D ∧
      Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) n)
        atTop (𝓝 (faceProfile S Y D V U)) := by
  obtain ⟨w,⟨hw,hwroot⟩,hwuniq⟩ := faceProfile_root S hS Y hD hY
  have hfeas0 (j : ι) (hj : j∈S) : 0≤U+Y j :=
    le_of_tendsto_of_tendsto tendsto_const_nhds (hu.add (hy j hj))
      (hfeas.mono fun n h ↦ (h j hj).1.le)
  have hwfeas (j : ι) (hj : j∈S) : 0<w+Y j ∧ 0<w+V := by
    constructor <;> linarith [hw j hj,hY j hj]
  have hwlim := faceLocal_tendsto S hD hd (tendsto_const_nhds (x:=w)) hv hy hwfeas
  have hU (j : ι) (hj : j∈S) : -Y j<U := by
    by_contra! h
    have hz : U+Y j=0 := by linarith [hfeas0 j hj]
    have hgap : 0<U+V := by linarith [hY j hj]
    have hh := faceLocal_wall S hj hD hd hu hv hy hz hgap hfeas
    have hbad := (hcomp w hw).and
      ((hwlim.eventually (Ioi_mem_nhds (show faceProfile S Y D V w-1<faceProfile S Y D V w by linarith))).and
        (hh.eventually (eventually_le_atBot (faceProfile S Y D V w-1))))
    obtain ⟨n,hn,hlo,hhi⟩ := hbad.exists
    linarith
  have hUfeas (j : ι) (hj : j∈S) : 0<U+Y j ∧ 0<U+V := by
    constructor <;> linarith [hU j hj,hY j hj]
  have hUlim := faceLocal_tendsto S hD hd hu hv hy hUfeas
  have hcmp := le_of_tendsto_of_tendsto hwlim hUlim (hcomp w hw)
  have he : U=w := by
    by_contra h
    exact (not_lt_of_ge hcmp) (faceProfile_strict_max S hS Y hY hw hU hwroot h)
  exact ⟨hU,by rw [he]; exact hwroot,hUlim⟩


/-- Holding the right-face mode at its true value forces a free upper
endpoint to coincide with it, whenever the sample is compatible.
D can also hold the lower endpoint, since the comparison keeps it fixed. -/
theorem held_right_mode_upper_exact {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a b c : ℝ} {D : Set Param} (ha : a<c) (hb : c≤b)
    (hx : ∀ i,a<x i ∧ x i≤c)
    (hD : (a,c,c)∈D) (hm : IsMaxOn (likelihood x) D (a,b,c)) :
    b=c := by
  by_contra h
  exact (not_lt_of_ge (hm hD))
    (upper_shrink_likelihood hn x ha (lt_of_le_of_ne hb (Ne.symm h)) hx)

/-- With all preceding arrivals fixed, the root-profile tie level has
zero mass under any atomless law for the next arrival. This proves the
conditional null-set calculation without an analytic zero-set theorem. -/
theorem faceProfile_tie_null {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) (d H : ℝ) (ν : Measure ℝ) [NullSingletonClass ν] :
    ν {z | (∀ j∈S,y j<z) ∧ ∃ u, (∀ j∈S,-y j<u) ∧
      faceProfileScore S y z u=1/d ∧ faceProfile S y d z u=H}=0 := by
  classical
  let T := {z | (∀ j∈S,y j<z) ∧ ∃ u, (∀ j∈S,-y j<u) ∧
      faceProfileScore S y z u=1/d ∧ faceProfile S y d z u=H}
  have hbad {z₁ z₂ z₃ : ℝ} (h₁ : z₁∈T) (h₂ : z₂∈T) (h₃ : z₃∈T)
      (h12 : z₁<z₂) (h23 : z₂<z₃) : False := by
    obtain ⟨hy, u₁,hu₁,hr₁,hH₁⟩ := h₁
    obtain ⟨_,u₂,hu₂,_,hH₂⟩ := h₂
    obtain ⟨_,u₃,hu₃,hr₃,hH₃⟩ := h₃
    exact faceProfile_no_three_ties S hS y hy h12 h23 hu₁ hu₂ hu₃ hr₁ hr₃ hH₁ hH₂ hH₃
  change ν T=0
  have hpair (z z' : ℝ) : ν ({z,z'} : Set ℝ)=0 := by
    rw [show ({z,z'}:Set ℝ)={z}∪{z'} by ext x; simp [or_comm]]
    exact measure_union_null (measure_singleton z) (measure_singleton z')
  by_cases hT : T.Nonempty
  · obtain ⟨z₁,hz₁⟩ := hT
    by_cases h : ∃ z₂∈T,z₁<z₂
    · obtain ⟨z₂,hz₂,h12⟩ := h
      have hsub : T⊆{z₁,z₂} := by
        intro z hz
        rcases lt_trichotomy z z₁ with a | a | a
        · exact (hbad hz hz₁ hz₂ a h12).elim
        · simp [a]
        · rcases lt_trichotomy z z₂ with b | b | b
          · exact (hbad hz₁ hz hz₂ a b).elim
          · simp [b]
          · exact (hbad hz₁ hz₂ hz h12 b).elim
      exact measure_mono_null hsub (hpair z₁ z₂)
    · push Not at h
      by_cases h' : ∃ z₂∈T,z₂<z₁
      · obtain ⟨z₂,hz₂,h21⟩ := h'
        have hsub : T⊆{z₂,z₁} := by
          intro z hz
          rcases lt_trichotomy z z₂ with a | a | a
          · exact (hbad hz hz₂ hz₁ a h21).elim
          · simp [a]
          · rcases lt_trichotomy z z₁ with b | b | b
            · exact (hbad hz₂ hz hz₁ a b).elim
            · simp [b]
            · exact (not_lt_of_ge (h z hz) b).elim
        exact measure_mono_null hsub (hpair z₂ z₁)
      · push Not at h'
        have hsub : T⊆{z₁} := by
          intro z hz
          exact le_antisymm (h z hz) (h' z hz)
        exact measure_mono_null hsub (measure_singleton _)
  · rw [Set.not_nonempty_iff_eq_empty.mp hT]
    simp

end Asymptotics.Endpoint.Triang

end
