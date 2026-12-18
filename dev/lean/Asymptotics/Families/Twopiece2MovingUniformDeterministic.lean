module
public import Asymptotics.Families.Twopiece2MovingUniformGeometry
public import Asymptotics.Families.Twopiece2MovingUniformBounds
public import Asymptotics.Families.Twopiece2UniformSharp
public import Asymptotics.Families.Twopiece2HeldUniformLimit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformDeterministic
open Threshold Twopiece2MovingUniformGeometry Twopiece2MovingUniformBounds

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ : ℝ}

/-- The exact endpoint identities and bounded-window comparison yield
a deterministic approximation to the fitted pair. -/
theorem endpoint_error (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {r0 R M δ : ℝ} (hr0 : 0<r0) (hR : 0<R) (hM : 0<M) (hδ : 0<δ) :
    ∃ a>0, ∀ᶠ n : ℕ in atTop, ∀ (w : Ω) (m v : ℝ),
      (∀ i : ℕ, 0<Twopiece2HeldUniformPeel.radial μ (sqrt 3*σ) (s.obs i w) ∧
        Twopiece2HeldUniformPeel.radial μ (sqrt 3*σ) (s.obs i w)<1) →
      r0≤(n:ℝ)*Twopiece2HeldUniformDepth.depth s n w →
      (n:ℝ)*(sampleMin s n w-(μ-sqrt 3*σ))≤R →
      (n:ℝ)*(μ+sqrt 3*σ-sampleMax s n w)≤R →
      Twopiece2HeldUniformPeel.powerSum s n (n:ℝ) w≤M →
      (n:ℝ)/a≤v →
      (∀ m' : ℝ, ∀ z≥1, UnivariateML.Ged.logLik z (fun i : Fin n ↦ s.obs i w) (m',σ)≤
        UnivariateML.Ged.logLik v (fun i : Fin n ↦ s.obs i w) (m,σ)) →
      |(n:ℝ)*(m-midpoint s n w)|<δ ∧
      |(n:ℝ)*log n/v-(n:ℝ)*(1-radius s (sqrt 3*σ) n w)|<δ := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  let C := R/ρ
  have hC : 0<C := div_pos hR hρ
  let B := max r0 (2*C)
  have hB : 0<B := hr0.trans_le (le_max_left _ _)
  let N := exp (2*C)*(M+1)
  have hN : 0<N := by dsimp [N]; positivity
  let ε := min (1/2) (δ/(8*B))
  have hε : 0<ε := lt_min (by norm_num) (div_pos hδ (by positivity))
  have hε2 : ε≤1/2 := min_le_left _ _
  have heps : 2*B*ε≤(δ/2)/2 := by
    calc
      _ ≤ 2*B*(δ/(8*B)) := mul_le_mul_of_nonneg_left (min_le_right _ _) (by positivity)
      _ = _ := by field_simp [hB.ne']; ring
  let a := min 1 (δ/(2*(ρ*N*exp B)))
  have ha : 0<a := lt_min one_pos (div_pos hδ (by positivity))
  have ha1 : a≤1 := min_le_left _ _
  refine ⟨a,ha,?_⟩
  have hsharp := Twopiece2MovingUniformSharp.sharp_profile hr0 (le_max_left r0 (2*C))
    hN hε (hε2.trans_lt (by norm_num)) hσ
  filter_upwards [eventually_gt_atTop (1:ℕ),hsharp,
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (max (2*C) (4*C^2/δ)))] with n hn hs hnlarge
  have hn0 : 0<n := zero_lt_one.trans hn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  intro w m v hobs hlo hL hH hsum hv hmax
  obtain ⟨he,⟨i,hi⟩,⟨j,hj⟩⟩ := extreme_witness s hn0 w
  have hLi : |s.obs i w-μ|<ρ := (div_lt_one hρ).mp (hobs i).2
  have hHj : |s.obs j w-μ|<ρ := (div_lt_one hρ).mp (hobs j).2
  rw [hi] at hLi
  rw [hj] at hHj
  have hlp : 0<sampleMin s n w-(μ-ρ) := by linarith [(abs_lt.mp hLi).1]
  have hhp : 0<μ+ρ-sampleMax s n w := by linarith [(abs_lt.mp hHj).2]
  let r := radius s ρ n w
  let u := depth s ρ n w
  have hg : (n:ℝ)*(1-r)≤C := by
    apply (le_div_iff₀ hρ).2
    dsimp [r,radius] 
    have heq : (n:ℝ)*(1-(sampleMax s n w-sampleMin s n w)/(2*ρ))*ρ =
      ((n:ℝ)*(sampleMin s n w-(μ-ρ))+(n:ℝ)*(μ+ρ-sampleMax s n w))/2 := by field_simp [hρ.ne']; ring
    rw [heq]
    linarith only [hL,hH]
  have hr1 : r<1 := by dsimp [r,radius]; exact (div_lt_one (by positivity)).2 (by linarith)
  have hrhalf : 1/2<r := by
    have h : 1-r≤C/n := (le_div_iff₀' hn').2 hg
    have hnC := (le_max_left (2*C) (4*C^2/δ)).trans_lt hnlarge
    have hC' : C/n<1/2 := (div_lt_iff₀ hn').2 (by linarith)
    linarith
  have hr : 0<r := by linarith
  have hu : 0<u := neg_pos.mpr (log_neg hr hr1)
  have hexp : exp (-u)=r := by simp [u,depth,r,exp_log hr]
  have hlog := log_depth_bound hr hr1.le
  have huR : (n:ℝ)*u≤B := by
    have h := mul_le_mul_of_nonneg_left hlog.2 hn'.le
    rw [← mul_div_assoc] at h
    change (n:ℝ)*u≤(n:ℝ)*(1-r)/r at h
    refine h.trans ((div_le_div_of_nonneg_right hg hr.le).trans ?_)
    exact ((div_le_iff₀ hr).2 (by nlinarith only [mul_le_mul_of_nonneg_left hrhalf.le hC.le])).trans (le_max_right _ _)
  have hlower : r0≤(n:ℝ)*u := by
    have hmaxR := (Twopiece2HeldUniformDepth.max_witness s hn0 w).1
    have hri : r≤Twopiece2HeldUniformDepth.maxRadius s n w := by
      apply (div_le_iff₀ (show 0<2*ρ by positivity)).2
      have h1 := (div_le_iff₀ hρ).mp (hmaxR i)
      have h2 := (div_le_iff₀ hρ).mp (hmaxR j)
      change |s.obs i w-μ|≤_ at h1
      change |s.obs j w-μ|≤_ at h2
      rw [hi] at h1
      rw [hj] at h2
      linarith [neg_abs_le (sampleMin s n w-μ),le_abs_self (sampleMax s n w-μ)]
    apply hlo.trans
    apply mul_le_mul_of_nonneg_left _ hn'.le
    exact neg_le_neg (log_le_log hr hri)
  have hmid : |midpoint s n w-μ|/ρ≤C/n := by
    have h1 : sampleMin s n w-(μ-ρ)≤R/n :=
      (le_div_iff₀' hn').2 hL
    have h2 : μ+ρ-sampleMax s n w≤R/n :=
      (le_div_iff₀' hn').2 hH
    apply (div_le_iff₀ hρ).2
    rw [show C/(n:ℝ)*ρ=R/n by dsimp [C]; field_simp [hn'.ne',hρ.ne']]
    exact abs_le.mpr ⟨by dsimp [Twopiece2MovingUniformGeometry.midpoint]; linarith,by dsimp [Twopiece2MovingUniformGeometry.midpoint]; linarith⟩
  have hsum' : (∑ i : Fin n,(|s.obs i w-μ|/ρ)^(n:ℝ))≤M := by
    rw [Twopiece2HeldUniformPeel.powerSum] at hsum
    exact (Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (|s.obs i w-μ|/ρ)^(n:ℝ)) n).trans_le hsum
  have hsN := shifted_sum hn0 hρ hC.le hmid (fun i : Fin n ↦ s.obs i w) hsum'
  have hvn : (n:ℝ)≤v := ((le_div_iff₀ ha).2 (by simpa using mul_le_mul_of_nonneg_left ha1 hn'.le)).trans hv
  have hvp : 0<v := hn'.trans_le hvn
  have hmidR := mid_radius_bound s hρ hn0 w
  have htrial := trial_radius_witness s hρ hn0 w m
  change ∀ i : Fin n, |s.obs i w-midpoint s n w|/ρ≤r at hmidR
  change ∃ i : Fin n, r+|m-midpoint s n w|/ρ≤|s.obs i w-m|/ρ at htrial
  rw [← hexp] at hmidR htrial
  have hwit : ∃ i : Fin n, exp (-u)≤|s.obs i w-m|/ρ := by
    obtain ⟨i,hi⟩ := htrial
    exact ⟨i,(le_add_of_nonneg_right (by positivity : 0≤|m-midpoint s n w|/ρ)).trans hi⟩
  obtain ⟨hlo',hhi'⟩ := hs (fun i : Fin n ↦ s.obs i w) (midpoint s n w) m u v hlower huR hmidR hwit hsN hvn (hmax (midpoint s n w))
  have hshape := Twopiece2HeldUniformLimit.error_bound (by exact_mod_cast hn) hu hvp hε hε2 huR
    (by positivity : 0<δ/2) heps hlo' hhi'
  have hmin : (∑ i : Fin n,(|s.obs i w-m|/ρ)^v)≤∑ i : Fin n,(|s.obs i w-midpoint s n w|/ρ)^v := by
    have h := hmax (midpoint s n w) v (by linarith [hvn,show 1<(n:ℝ) by exact_mod_cast hn])
    have h' := add_le_add_left h ((n:ℝ)*log (2*ρ))
    dsimp [ρ] at h'
    rw [GedUniformHeldMoments.held_contrast hvp hσ,GedUniformHeldMoments.held_contrast hvp hσ] at h'
    exact le_of_mul_le_mul_left (by linarith only [h']) (exp_pos _)
  have hloc := location_error hρ hu hn0 hvn (fun i : Fin n ↦ s.obs i w) hmidR htrial hsN hmin
  constructor
  · rw [abs_mul,abs_of_nonneg hn'.le]
    have hnv : (n:ℝ)/v≤a := (div_le_iff₀ hvp).2 (by
      have ht := (div_le_iff₀ ha).mp hv
      simpa only [mul_comm] using ht)
    calc
      _ ≤ (n:ℝ)*(ρ*N*exp ((n:ℝ)*u)/v) := mul_le_mul_of_nonneg_left hloc hn'.le
      _ = ((n:ℝ)/v)*(ρ*N*exp ((n:ℝ)*u)) := by ring
      _ ≤ a*(ρ*N*exp B) := by gcongr
      _ ≤ δ/2 := by
        have ht := mul_le_mul_of_nonneg_right (min_le_right 1 (δ/(2*(ρ*N*exp B)))) (by positivity : 0≤ρ*N*exp B)
        refine ht.trans_eq ?_
        field_simp [show ρ*N*exp B≠0 by positivity]
      _ < δ := by linarith
  · have hlogerr : |(n:ℝ)*u-(n:ℝ)*(1-r)|<δ/2 := by
      have hlow := mul_le_mul_of_nonneg_left hlog.1 hn'.le
      change (n:ℝ)*(1-r)≤(n:ℝ)*u at hlow
      rw [abs_of_nonneg (sub_nonneg.mpr hlow)]
      have hup := mul_le_mul_of_nonneg_left hlog.2 hn'.le
      rw [← mul_div_assoc] at hup
      change (n:ℝ)*u≤(n:ℝ)*(1-r)/r at hup
      have heq : (n:ℝ)*(1-r)/r-(n:ℝ)*(1-r) = ((n:ℝ)*(1-r))*(1-r)/r := by field_simp [hr.ne']
      have hp : (n:ℝ)*(1-r)*(1-r)/r≤2*C^2/n := by
        have h1 : (n:ℝ)*(1-r)*(1-r)≤C*(C/n) := by
          apply mul_le_mul hg ((le_div_iff₀' hn').2 hg) (by linarith) hC.le
        calc
          _ ≤ C*(C/n)/r := div_le_div_of_nonneg_right h1 hr.le
          _ ≤ C*(C/n)/(1/2) := div_le_div_of_nonneg_left (by positivity) (by norm_num) hrhalf.le
          _ = _ := by ring
      have hn2 := (le_max_right (2*C) (4*C^2/δ)).trans_lt hnlarge
      have hh : 2*C^2/n<δ/2 := (div_lt_iff₀ hn').2 (by
        have ht := (div_lt_iff₀ hδ).mp hn2
        nlinarith)
      change (n:ℝ)*u-(n:ℝ)*(1-r)<δ/2
      linarith only [hup,heq,hp,hh]
    exact (abs_sub_le _ _ _).trans_lt (by linarith only [hshape,hlogerr])

end Asymptotics.Twopiece2MovingUniformDeterministic
