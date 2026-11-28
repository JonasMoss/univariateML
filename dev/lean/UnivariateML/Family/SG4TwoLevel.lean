module

public import UnivariateML.Family.SG4FreeWidth
public import UnivariateML.Family.SG4HeldSdSkew
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false

/-! # The two-extreme SGED escape bound -/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.SG4TwoLevel

open SG4Chart

noncomputable section

def shapeProfile (m t : ℝ) : ℝ :=
  t*log t-t*(1+log m)-log (normalizer t)

private def approx (m : ℝ) (N : ℕ) (t : ℝ) : ℝ :=
  t*log t-t*(1+log m) - BohrMollerup.logGammaSeq (1+t) N

private def score (m : ℝ) (N : ℕ) (t : ℝ) : ℝ :=
  log t+1-(1+log m) - (log N-∑ j ∈ Finset.range (N+1), (1+t+(j:ℝ))⁻¹)

private theorem approx_deriv {m : ℝ} {N : ℕ} {t : ℝ} (ht : 0 < t) :
    HasDerivAt (approx m N) (score m N t) t := by
  have hs (j : ℕ) : HasDerivAt (fun u : ℝ ↦ log (1+u+(j:ℝ)))
      (1+t+(j:ℝ))⁻¹ t := by
    have h := (((hasDerivAt_id t).const_add 1).add_const (j:ℝ)).log (show 1+t+(j:ℝ) ≠ 0 from (by positivity : 0 < 1+t+(j:ℝ)).ne')
    simpa only [id_eq,add_comm t 1,one_div] using h
  have hs' := HasDerivAt.fun_sum (u := Finset.range (N+1)) (fun j _ ↦ hs j)
  have h := ((hasDerivAt_mul_log ht.ne').sub ((hasDerivAt_id t).mul_const (1+log m))).sub
    (((((hasDerivAt_id t).const_add 1).mul_const (log N)).add_const (log (Nat.factorial N))).sub hs')
  refine (h.congr_deriv (by simp only [score,one_mul])).congr_of_eventuallyEq ?_
  exact .of_forall (fun _ ↦ rfl)

private theorem score_deriv {m : ℝ} {N : ℕ} {t : ℝ} (ht : 0 < t) :
    HasDerivAt (score m N) (t⁻¹ - ∑ j ∈ Finset.range (N+1), (1+t+(j:ℝ))⁻¹ ^ 2) t := by
  have hs (j : ℕ) : HasDerivAt (fun u : ℝ ↦ (1+u+(j:ℝ))⁻¹)
      (-(1+t+(j:ℝ))⁻¹ ^ 2) t := by
    have h := (((hasDerivAt_id t).const_add 1).add_const (j:ℝ)).inv (show 1+t+(j:ℝ) ≠ 0 from (by positivity : 0 < 1+t+(j:ℝ)).ne')
    refine (h.congr_deriv ?_).congr_of_eventuallyEq (.of_forall fun _ ↦ rfl)
    simp only [id_eq,div_eq_mul_inv,one_mul,← inv_pow,neg_mul]
  have hs' := HasDerivAt.fun_sum (u := Finset.range (N+1)) (fun j _ ↦ hs j)
  have hd := (((hasDerivAt_log ht.ne').add_const 1).sub_const (1+log m)).sub
    (hs'.const_sub (log N))
  refine (hd.congr_deriv (by simp only [Finset.sum_neg_distrib,neg_neg])).congr_of_eventuallyEq ?_
  exact .of_forall (fun _ ↦ rfl)

private theorem inverse_square_sum {t : ℝ} (ht : 0 < t) (N : ℕ) :
    ∑ j ∈ Finset.range N, ((1+t+(j:ℝ))⁻¹)^2 ≤ t⁻¹-(t+N)⁻¹ := by
  induction N with
  | zero => simp
  | succ N hN =>
    rw [Finset.sum_range_succ]
    let x := t+N
    have hx : 0 < x := by dsimp [x]; positivity
    have hx' : 0 < x+1 := by positivity
    have hterm : (x+1)⁻¹ ^ 2 ≤ x⁻¹-(x+1)⁻¹ := by
      rw [inv_pow]
      calc
        _ ≤ (x*(x+1))⁻¹ := inv_anti₀ (mul_pos hx hx') (by
          rw [pow_two]
          exact mul_le_mul_of_nonneg_right (by linarith) hx'.le)
        _ = _ := by field_simp [hx.ne',hx'.ne']; ring
    have h := add_le_add hN hterm
    have ha : 1+t+(N:ℝ)=x+1 := by dsimp [x]; ring
    have hb : t+(↑(N+1):ℝ)=x+1 := by push_cast; dsimp [x]; ring
    rw [ha,hb]
    linarith only [h]

private theorem approx_cont {m : ℝ} {N : ℕ} {t : ℝ} (ht : 0 ≤ t) :
    ContinuousAt (approx m N) t := by
  have hlog (j : ℕ) : ContinuousAt (fun u : ℝ ↦ log (1+u+(j:ℝ))) t := by
    have h : ContinuousAt (fun u : ℝ ↦ 1+u+(j:ℝ)) t := by fun_prop
    exact h.log (by positivity)
  have hs : ContinuousAt (fun u : ℝ ↦ ∑ j ∈ Finset.range (N+1), log (1+u+(j:ℝ))) t :=
    tendsto_finsetSum _ fun j _ ↦ (hlog j).tendsto
  have hc := continuous_mul_log.continuousAt (x := t)
  unfold approx BohrMollerup.logGammaSeq
  fun_prop

private theorem approx_convex (m : ℝ) (N : ℕ) : ConvexOn ℝ (Icc 0 1) (approx m N) := by
  apply convexOn_of_deriv2_nonneg (convex_Icc _ _)
    (fun t ht ↦ (approx_cont ht.1).continuousWithinAt)
  · intro t ht
    rw [interior_Icc] at ht
    exact (approx_deriv (m := m) (N := N) ht.1).differentiableAt.differentiableWithinAt
  · have hs : DifferentiableOn ℝ (score m N) (interior (Icc (0 : ℝ) 1)) := by
      intro t ht
      rw [interior_Icc] at ht
      exact (score_deriv (m := m) (N := N) ht.1).differentiableAt.differentiableWithinAt
    refine hs.congr fun t ht ↦ ?_
    rw [interior_Icc] at ht
    exact (approx_deriv ht.1).deriv
  · intro t ht
    rw [interior_Icc] at ht
    have hh : deriv (approx m N) =ᶠ[𝓝 t] score m N :=
      (lt_mem_nhds ht.1).mono fun u hu ↦ (approx_deriv hu).deriv
    change 0 ≤ deriv (deriv (approx m N)) t
    rw [hh.deriv_eq,(score_deriv (m := m) (N := N) ht.1).deriv]
    have h := inverse_square_sum ht.1 (N+1)
    exact sub_nonneg.mpr (h.trans (sub_le_self _ (inv_nonneg.mpr (by positivity [ht.1]))))

/-- The two-extreme profiled log height is convex in reciprocal shape
down to zero. A finite Gamma-product approximation gives the
inverse-square sum bound without differentiating an infinite series. -/
theorem shape_profile_convex (m : ℝ) : ConvexOn ℝ (Icc 0 1) (shapeProfile m) := by
  have ht {t : ℝ} (h : 0 ≤ t) :
      Tendsto (fun N ↦ approx m N t) atTop (𝓝 (shapeProfile m t)) :=
    ((BohrMollerup.tendsto_log_gamma (show 0 < 1+t by positivity)).const_sub
      (t*log t-t*(1+log m)))
  refine ⟨convex_Icc _ _,?_⟩
  intro a ha b hb r s hr hs hrs
  have hab : 0 ≤ r*a+s*b := add_nonneg (mul_nonneg hr ha.1) (mul_nonneg hs hb.1)
  exact le_of_tendsto_of_tendsto (ht hab) (((ht ha.1).const_mul r).add ((ht hb.1).const_mul s))
    (.of_forall fun N ↦ (approx_convex m N).2 ha hb hr hs hrs)

/-- Every shape lies below the chord joining the uniform and Laplace
values in the two-extreme profile. -/
theorem shape_profile_chord (m : ℝ) {t : ℝ} (ht : t ∈ Icc 0 1) :
    shapeProfile m t ≤ t*(-1-log m) := by
  obtain ⟨_,hc⟩ := shape_profile_convex m
  have h := hc (show (0:ℝ) ∈ Icc 0 1 by norm_num) (show (1:ℝ) ∈ Icc 0 1 by norm_num)
    (a := 1-t) (b := t) (sub_nonneg.mpr ht.2) ht.1 (by ring)
  norm_num [shapeProfile,normalizer,Gamma_one] at h
  unfold shapeProfile normalizer
  linarith

/-- Total likelihood bound from profiling width after retaining the
smaller extreme mass. The bound is strict for every interior skew. -/
noncomputable def profileHeight (n : ℕ) (R m t : ℝ) : ℝ :=
  exp ((n : ℝ)*(shapeProfile m t - log R))

private theorem scale_profile {R m S t : ℝ} (hR : 0 < R) (hm : 0 < m)
    (hS : 0 < S) (ht : 0 < t) :
    -log (S*normalizer t)-m*(R/S)^(1/t) ≤ shapeProfile m t-log R := by
  let u := m*(R/S)^(1/t)/t
  have hp : 0 < (R/S)^(1/t) := rpow_pos_of_pos (div_pos hR hS) _
  have hu : 0 < u := div_pos (mul_pos hm hp) ht
  have hulog : log u = log m+(1/t)*(log R-log S)-log t := by
    unfold u
    rw [log_div (mul_pos hm hp).ne' ht.ne',log_mul hm.ne' hp.ne',
      log_rpow (div_pos hR hS),log_div hR.ne' hS.ne']
  have htlog : t*log u = t*log m+(log R-log S)-t*log t := by
    rw [hulog]
    field_simp [ht.ne']
  have he : m*(R/S)^(1/t)=t*u := by unfold u; field_simp [ht.ne']
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
  rw [he,log_mul hS.ne' hΓ.ne',shapeProfile]
  linarith [mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hu) ht.le]

private theorem pair_ratio_lower {L H c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    (H-L)/S ≤ ((1-z)/2)*ratio L c S z+(1-(1-z)/2)*ratio H c S z := by
  let w := (1-z)/2
  have hw : 0 < w := by dsimp [w]; linarith [hz.2]
  have hw' : 0 < 1-w := by dsimp [w]; linarith [hz.1]
  have hwz : 1-w=(1+z)/2 := by dsimp [w]; ring
  have hl : (c-L)/S ≤ w*ratio L c S z := by
    calc
      _ = w*((c-L)/(S*w)) := by field_simp [hS.ne',hw.ne']
      _ ≤ _ := mul_le_mul_of_nonneg_left (le_max_left _ _) hw.le
  have hh : (H-c)/S ≤ (1-w)*ratio H c S z := by
    calc
      _ = (1-w)*((H-c)/(S*(1-w))) := by field_simp [hS.ne',hw'.ne']
      _ ≤ _ := by rw [hwz]; exact mul_le_mul_of_nonneg_left (le_max_right _ _) (by linarith)
  rw [show H-L=(c-L)+(H-c) by ring,add_div]
  exact add_le_add hl hh

open SG4HeldSdSkew (count count_pos sum_levels)

/-- Every finite fit is strictly below the width-profiled bound
from the smaller multiplicity at two distinct sample levels. -/
theorem finite_strict_bound {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    {p : Chart} (hp : p ∈ finite) :
    let m := min (count x (x i)) (count x (x j)) / (n : ℝ)
    value x p < profileHeight n (x j-x i) m p.2.2.1 := by
  intro m
  let S := p.2.1
  let t := p.2.2.1
  let z := p.2.2.2
  let M := min (count x (x i)) (count x (x j))
  let L := x i
  let H := x j
  have hR : 0 < H-L := sub_pos.mpr hij
  have hS : 0 < S := hp.2.1
  have ht : 0 < t := hp.2.2.1.1
  have hz : z ∈ Ioo (-1 : ℝ) 1 := hp.2.2.2
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hM : 0 < M := lt_min (count_pos x i) (count_pos x j)
  have hm : 0 < m := div_pos hM hn'
  have hM' : (n : ℝ)*m = M := by dsimp [m,M]; field_simp [hn'.ne']
  let w := (1-z)/2
  have hw : w ∈ Ioo 0 1 := ⟨by dsimp [w]; linarith [hz.2],by dsimp [w]; linarith [hz.1]⟩
  let r (u : ℝ) := ratio u p.1 S z
  have hr (u : ℝ) : 0 ≤ r u := ratio_nonneg hS hz
  have he := pair_ratio_lower (L := L) (H := H) (c := p.1) hS hz
  have he' : 0 < w*r L+(1-w)*r H := (div_pos hR hS).trans_le he
  have hs : M*((H-L)/S)^(1/t) < ∑ k, (r (x k))^(1/t) := by
    calc
      _ ≤ M*(w*r L+(1-w)*r H)^(1/t) := mul_le_mul_of_nonneg_left
        (rpow_le_rpow (div_pos hR hS).le he (one_div_pos.mpr ht).le) hM.le
      _ < count x L*(r L)^(1/t)+count x H*(r H)^(1/t) :=
        SG3Localization.strict_extreme_power_bound (one_div_pos.mpr ht) hM
          (min_le_left _ _) (min_le_right _ _) hw (hr L) (hr H) he'
      _ ≤ _ := by
        classical
        rw [sum_levels x hij.ne (fun u ↦ (r u)^(1/t))]
        exact le_add_of_nonneg_right (Finset.sum_nonneg fun k _ ↦ rpow_nonneg (hr (x k)) _)
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
  change (S*normalizer t)⁻¹ ^ n * exp (-∑ k, (r (x k))^(1/t)) <
    exp ((n : ℝ)*(shapeProfile m t - log (H-L)))
  rw [← exp_log (inv_pos.mpr (mul_pos hS hΓ)),← exp_nat_mul,← exp_add,log_inv]
  apply exp_lt_exp.mpr
  have h := mul_le_mul_of_nonneg_left (scale_profile hR hm hS ht) hn'.le
  rw [← hM'] at hs
  linarith

private theorem endpoint_bound {n : ℕ} (R m : ℝ) {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    profileHeight n R m t ≤ max (profileHeight n R m 0) (profileHeight n R m 1) := by
  have h₀ : shapeProfile m 0 = 0 := by simp [shapeProfile,normalizer,Gamma_one]
  have h₁ : shapeProfile m 1 = -1-log m := by norm_num [shapeProfile,normalizer]; ring
  have h := shape_profile_chord m ht
  by_cases hsign : 0 ≤ -1-log m
  · refine le_trans ?_ (le_max_right _ _)
    unfold profileHeight
    rw [h₁]
    apply exp_le_exp.mpr
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
    linarith [mul_le_mul_of_nonneg_right ht.2 hsign]
  · refine le_trans ?_ (le_max_left _ _)
    unfold profileHeight
    rw [h₀]
    apply exp_le_exp.mpr
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
    linarith [mul_nonpos_of_nonneg_of_nonpos ht.1 (le_of_not_ge hsign)]

private theorem laplace_half_exact {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hx : ∀ k, x k = x i ∨ x k = x j) :
    let R := x j-x i
    let m := count x (x j) / (n : ℝ)
    rightHalf x (x i) (m*R) 1 = profileHeight n R m 1 := by
  classical
  intro R m
  have hR : 0 < R := sub_pos.mpr hij
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hm : 0 < m := div_pos (count_pos x j) hn'
  have hS : 0 < m*R := mul_pos hm hR
  have hsupport (k : Fin n) : x i ≤ x k := by
    rcases hx k with h | h
    · exact h.symm ▸ le_rfl
    · exact h.symm ▸ hij.le
  have hsum : ∑ k, ((x k-x i)/(m*R))^(1/(1:ℝ)) = (n : ℝ) := by
    let loss (y : ℝ) := ((y-x i)/(m*R))^(1/(1:ℝ))
    have hempty : (Finset.univ.filter fun k ↦ x k ≠ x i ∧ x k ≠ x j) = ∅ := by
      apply Finset.eq_empty_iff_forall_notMem.mpr
      intro k hk
      have h := (Finset.mem_filter.mp hk).2
      exact (hx k).elim h.1 h.2
    change ∑ k, loss (x k) = (n : ℝ)
    rw [sum_levels x hij.ne loss,hempty,Finset.sum_empty,add_zero]
    dsimp [loss]
    norm_num
    change count x (x j)*(R/(m*R)) = (n : ℝ)
    have he : count x (x j) = m*(n : ℝ) := by dsimp [m]; field_simp [hn'.ne']
    rw [he]
    field_simp [hm.ne',hR.ne']
  rw [rightHalf,ite_eq_left hsupport,hsum]
  have hΓ : normalizer 1 = 1 := by norm_num [normalizer]
  rw [hΓ,mul_one,← exp_log (inv_pos.mpr hS),← exp_nat_mul,← exp_add]
  unfold profileHeight shapeProfile
  rw [hΓ,log_one,log_inv,log_mul hm.ne' hR.ne']
  congr 1
  ring

private theorem count_reflect {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    count (fun k ↦ -x k) (-a) = count x a := by
  classical
  unfold count
  simp only [neg_inj]

private theorem all_free_none : SG4FreeWidth.domain none = finite := by
  ext p
  exact ⟨fun h ↦ h.1,fun h ↦ ⟨h,fun _ h ↦ by cases h⟩⟩

/-- For two distinct levels, the supremum is the larger of the uniform
and the favored half-Laplace profiles. No finite fit attains it.
The mass threshold compares these two heights exactly. -/
theorem two_level_escape {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hx : ∀ k, x k = x i ∨ x k = x j) :
    let R := x j-x i
    let m := min (count x (x i)) (count x (x j))/(n : ℝ)
    let U := profileHeight n R m 0
    let H := profileHeight n R m 1
    IsLUB (value x '' finite) (max U H) ∧
      (∀ p ∈ finite, value x p < max U H) ∧
      (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m) := by
  intro R m U H
  have hR : 0 < R := sub_pos.mpr hij
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hm : 0 < m := div_pos (lt_min (count_pos x i) (count_pos x j)) hn'
  have hlt (p : Chart) (hp : p ∈ finite) : value x p < max U H :=
    (finite_strict_bound x hij hp).trans_le
      (endpoint_bound R m ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩)
  have hU : U = R⁻¹ ^ n := by
    unfold U profileHeight shapeProfile
    simp only [normalizer,zero_mul,zero_sub,add_zero,Gamma_one,log_one,sub_zero]
    rw [← log_inv,exp_nat_mul,exp_log (inv_pos.mpr hR)]
  have hH : H = exp ((n : ℝ)*(-1-log m-log R)) := by
    have h₁ : shapeProfile m 1 = -1-log m := by norm_num [shapeProfile,normalizer]; ring
    unfold H profileHeight
    rw [h₁]
  let c := (x i+x j)/2
  have hsupport (k : Fin n) : x k ∈ SG4FreeWidth.support (c,R,0,0) := by
    rcases hx k with h | h <;> rw [h] <;>
      exact ⟨by dsimp [c,R]; linarith,by dsimp [c,R]; linarith⟩
  have hcond : (c,R,0,0) ∈ SG4FreeWidth.condition none := fun _ h ↦ by cases h
  have hu := SG4FreeWidth.uniform_reaches x hR (by norm_num) hcond hsupport
  rw [all_free_none,← hU] at hu
  have hh : ∃ c z : ℝ, SG4Envelope.Reaches finite (value x) (c,m*R,1,z) H := by
    have hS : 0 < m*R := mul_pos hm hR
    have hnorm {c z : ℝ} (hz : z = -1 ∨ z = 1) :
        (c,m*R,1,z) ∈ SG4FreeWidth.limitDomain none \ SG4FreeWidth.domain none := by
      refine ⟨⟨⟨mem_univ _,hS,by norm_num,?_⟩,fun _ h ↦ by cases h⟩,?_⟩
      · rcases hz with rfl | rfl <;> norm_num
      · intro hp
        have he := hp.1.2.2.2
        rcases hz with rfl | rfl
        · exact (lt_irrefl _) he.1
        · exact (lt_irrefl _) he.2
    by_cases h : count x (x j) ≤ count x (x i)
    · have hm' : m = count x (x j)/(n : ℝ) := by simp only [m,min_eq_right h]
      have he : SG4FreeWidth.face x (x i,m*R,1,1) = H := by
        have h1 : (1 : ℝ) ≠ 0 := one_ne_zero
        rw [SG4FreeWidth.face]
        simp only [ite_eq_right h1,ite_true]
        change rightHalf x (x i) (m*R) 1 = profileHeight n R m 1
        rw [hm']
        exact laplace_half_exact x hij hx
      refine ⟨x i,1,?_⟩
      have hh := SG4FreeWidth.positive_face_reaches x (hnorm (Or.inr rfl))
        (by rw [he]; exact exp_pos _)
      rwa [all_free_none,he] at hh
    · have hm' : m = count x (x i)/(n : ℝ) := by simp only [m,min_eq_left (le_of_not_ge h)]
      let y : Fin n → ℝ := fun k ↦ -x k
      have hy : ∀ k, y k = y j ∨ y k = y i := by
        intro k
        rcases hx k with h | h
        · exact Or.inr (congrArg Neg.neg h)
        · exact Or.inl (congrArg Neg.neg h)
      have hR' : y i-y j = R := by dsimp [y,R]; ring
      have hm'' : count y (y i)/(n : ℝ) = m := by rw [hm',count_reflect]
      have he : SG4FreeWidth.face x (x j,m*R,1,-1) = H := by
        have h1 : (1 : ℝ) ≠ 0 := one_ne_zero
        have hneg : (-1 : ℝ) ≠ 1 := by norm_num
        have hl := laplace_half_exact y (neg_lt_neg hij) hy
        rw [hR',hm''] at hl
        simpa only [SG4FreeWidth.face,ite_eq_right h1,ite_eq_right hneg,leftHalf] using hl
      refine ⟨x j,-1,?_⟩
      have hh := SG4FreeWidth.positive_face_reaches x (hnorm (Or.inl rfl))
        (by rw [he]; exact exp_pos _)
      rwa [all_free_none,he] at hh
  refine ⟨⟨?_,?_⟩,hlt,?_⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hlt p hp).le
  · intro M hM
    obtain ⟨q,hq,_,hq'⟩ := hu
    obtain ⟨_,_,p,hp,_,hp'⟩ := hh
    exact max_le (le_of_tendsto hq' (.of_forall fun k ↦ hM (mem_image_of_mem _ (hq k))))
      (le_of_tendsto hp' (.of_forall fun k ↦ hM (mem_image_of_mem _ (hp k))))
  · have he : U = exp ((n : ℝ)*(-log R)) := by
      simp [U,profileHeight,shapeProfile,normalizer,Gamma_one]
    simp only [he,hH,exp_lt_exp,mul_lt_mul_iff_right₀ hn']
    have hl : log (exp (-1)) = -1 := log_exp _
    have hpos : 0 < exp (-1) := exp_pos _
    constructor
    · rw [← log_lt_log_iff hm hpos,hl]
      constructor <;> intro h <;> linarith
    · rw [← log_lt_log_iff hpos hm,hl]
      constructor <;> intro h <;> nlinarith

private theorem right_half_bound {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    {c S t : ℝ} (hS : 0 < S) (ht : 0 < t) :
    rightHalf x c S t ≤ profileHeight n (x j-x i) (count x (x j)/(n : ℝ)) t := by
  classical
  let R := x j-x i
  let B := count x (x j)
  let m := B/(n : ℝ)
  have hR : 0 < R := sub_pos.mpr hij
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hm : 0 < m := div_pos (count_pos x j) hn'
  have hB : B = (n : ℝ)*m := by dsimp [m,B]; field_simp [hn'.ne']
  by_cases hs : ∀ k, c ≤ x k
  · let p (y : ℝ) := ((y-c)/S)^(1/t)
    have hp : (R/S)^(1/t) ≤ p (x j) :=
      rpow_le_rpow (div_nonneg hR.le hS.le)
        (div_le_div_of_nonneg_right (sub_le_sub_left (hs i) _) hS.le) (one_div_pos.mpr ht).le
    have hsum : (n : ℝ)*m*(R/S)^(1/t) ≤ ∑ k, p (x k) := by
      rw [← hB,sum_levels x hij.ne p]
      apply (mul_le_mul_of_nonneg_left hp (count_pos x j).le).trans
      have hL : 0 ≤ count x (x i)*p (x i) := mul_nonneg (count_pos x i).le
        (rpow_nonneg (div_nonneg (sub_nonneg.mpr (hs i)) hS.le) _)
      have hR : 0 ≤ ∑ k ∈ Finset.univ.filter (fun k ↦ x k ≠ x i ∧ x k ≠ x j), p (x k) :=
        Finset.sum_nonneg fun k _ ↦ rpow_nonneg (div_nonneg (sub_nonneg.mpr (hs k)) hS.le) _
      linarith only [hL,hR]
    rw [rightHalf,ite_eq_left hs,profileHeight]
    have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
    rw [← exp_log (inv_pos.mpr (mul_pos hS hΓ)),← exp_nat_mul,← exp_add,log_inv]
    apply exp_le_exp.mpr
    have hh := mul_le_mul_of_nonneg_left (scale_profile hR hm hS ht) hn'.le
    linarith only [hh,hsum]
  · rw [rightHalf,ite_eq_right hs]
    exact (exp_pos _).le

private theorem left_half_bound {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j)
    {c S t : ℝ} (hS : 0 < S) (ht : 0 < t) :
    leftHalf x c S t ≤ profileHeight n (x j-x i) (count x (x i)/(n : ℝ)) t := by
  have h := right_half_bound (fun k ↦ -x k) (neg_lt_neg hij) (c := -c) hS ht
  change leftHalf x c S t ≤ profileHeight n (-x i - -x j) (count (fun k ↦ -x k) (-x i)/(n : ℝ)) t at h
  rwa [count_reflect,show -x i - -x j = x j-x i by ring] at h

private theorem profile_anti {n : ℕ} (hn : 0 < n) (R : ℝ) {t a b : ℝ}
    (ht : 0 < t) (ha : 0 < a) (hab : a < b) : profileHeight n R b t < profileHeight n R a t := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold profileHeight shapeProfile
  apply exp_lt_exp.mpr
  apply mul_lt_mul_of_pos_left _ hn'
  linarith [mul_lt_mul_of_pos_left (log_lt_log ha hab) ht]

/-- On the strict side of the two-level mass threshold, every maximizing
cluster has the corresponding winning face. Above the threshold it is
a uniform on the range. Below it, reciprocal shape is one and the join
is the more frequent endpoint. -/
theorem two_level_winners {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hx : ∀ k, x k = x i ∨ x k = x j)
    (p : ℕ → Chart) (b : Chart) (hp : ∀ k, p k ∈ finite)
    (hb : Tendsto p atTop (𝓝 b)) :
    let R := x j-x i
    let a := count x (x i)
    let d := count x (x j)
    let m := min a d/(n : ℝ)
    let F := max (profileHeight n R m 0) (profileHeight n R m 1)
    Tendsto (value x ∘ p) atTop (𝓝 F) →
      ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
        ∀ k, x k ∈ SG4FreeWidth.support b) ∧
      ((m < exp (-1)) → b.2.2.1 = 1 ∧
        ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d))) := by
  intro R a d m F hv
  let U := profileHeight n R m 0
  let H := profileHeight n R m 1
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hR : 0 < R := sub_pos.mpr hij
  have ha : 0 < a := count_pos x i
  have hd : 0 < d := count_pos x j
  have hm : 0 < m := div_pos (lt_min ha hd) hn'
  obtain ⟨hlub,hlt,hUH,hHU⟩ := two_level_escape x hij hx
  have hno : ¬ ∃ q ∈ finite, IsMaxOn (value x) finite q := by
    rintro ⟨q,hq,hqm⟩
    exact (hlt q hq).not_ge (hlub.2 (by rintro _ ⟨v,hv,rfl⟩; exact hqm hv))
  have hcmp := SG4FreeWidth.allFree_criterion_failure hn x
  rcases hcmp with ⟨c,hconst,_,_⟩ | ⟨_,_,_,hnot⟩
  · exact (hij.ne ((hconst i).trans (hconst j).symm)).elim
  have hno' : ¬ ∃ q ∈ SG4FreeWidth.domain none,
      IsMaxOn (value x) (SG4FreeWidth.domain none) q := by simpa only [all_free_none] using hno
  obtain ⟨hlub',hcl⟩ := hnot hno'
  have hsup : sSup (SG4Envelope.faceHeights (SG4FreeWidth.domain none)
      (SG4FreeWidth.limitDomain none) (SG4FreeWidth.face x)) = F :=
    (by simpa only [all_free_none] using hlub' : IsLUB (value x '' finite) _).unique hlub
  have hv' := hv
  rw [← hsup] at hv'
  obtain ⟨hC,hE⟩ := hcl p b hb (fun k ↦ all_free_none.symm ▸ hp k) hv'
  rw [hsup] at hE
  rcases b with ⟨c,S,t,z⟩
  have hC' := hC.1.1
  have hS : 0 < S := hC'.2.1
  have ht : t ∈ Icc (0 : ℝ) 1 := hC'.2.2.1
  have hz : z ∈ Icc (-1 : ℝ) 1 := hC'.2.2.2
  have hU : U = R⁻¹ ^ n := by
    unfold U profileHeight shapeProfile
    simp only [normalizer,zero_mul,zero_sub,add_zero,Gamma_one,log_one,sub_zero]
    rw [← log_inv,exp_nat_mul,exp_log (inv_pos.mpr hR)]
  have h₀ : shapeProfile m 0 = 0 := by simp [shapeProfile,normalizer,Gamma_one]
  have h₁ : shapeProfile m 1 = -1-log m := by norm_num [shapeProfile,normalizer]; ring
  have hfaceBound (ht' : 0 < t) :
      (z = 1 ∧ SG4FreeWidth.face x (c,S,t,z) ≤ profileHeight n R (d/(n : ℝ)) t) ∨
      (z = -1 ∧ SG4FreeWidth.face x (c,S,t,z) ≤ profileHeight n R (a/(n : ℝ)) t) := by
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz with rfl | rfl | h
    · right
      refine ⟨rfl,?_⟩
      have hne : (-1 : ℝ) ≠ 1 := by norm_num
      simpa only [SG4FreeWidth.face,ite_eq_right ht'.ne',ite_eq_right hne] using left_half_bound x hij hS ht' (c := c)
    · left
      exact ⟨rfl,by simpa only [SG4FreeWidth.face,ite_eq_right ht'.ne',ite_true] using
        right_half_bound x hij hS ht' (c := c)⟩
    · exact (hC.2 ⟨⟨mem_univ _,hS,⟨ht',ht.2⟩,h⟩,hC.1.2⟩).elim
  have hmCmp (v : ℝ) (h : m ≤ v) (ht' : 0 < t) :
      profileHeight n R v t ≤ profileHeight n R m t := by
    rcases h.eq_or_lt with rfl | h
    · exact le_rfl
    · exact (profile_anti hn R ht' hm h).le
  have hhalf (ht' : 0 < t) : SG4FreeWidth.face x (c,S,t,z) ≤ profileHeight n R m t := by
    rcases hfaceBound ht' with ⟨_,h⟩ | ⟨_,h⟩
    · exact h.trans (hmCmp _ (div_le_div_of_nonneg_right (min_le_right a d) hn'.le) ht')
    · exact h.trans (hmCmp _ (div_le_div_of_nonneg_right (min_le_left a d) hn'.le) ht')
  have hpos : 0 < F := (exp_pos _).trans_le (le_max_left U H)
  classical
  constructor
  · intro hmf
    have hlog : -1-log m < 0 := by
      have h := log_lt_log (exp_pos _) hmf
      rw [log_exp] at h
      linarith
    have hF : F = U := max_eq_left (hHU.mpr hmf).le
    have ht₀ : t = 0 := by
      by_contra h
      have ht' : 0 < t := lt_of_le_of_ne ht.1 (fun e ↦ h e.symm)
      have hprofile : profileHeight n R m t < U := by
        unfold U profileHeight
        rw [h₀]
        apply exp_lt_exp.mpr
        apply mul_lt_mul_of_pos_left _ hn'
        linarith [shape_profile_chord m ht,mul_neg_of_pos_of_neg ht' hlog]
      exact (hhalf ht').not_gt (by rw [hE,hF]; exact hprofile)
    subst t
    have hsup : ∀ k, x k ∈ SG4FreeWidth.support (c,S,0,z) := by
      by_contra h
      have he : SG4FreeWidth.face x (c,S,0,z) = 0 := by
        simp only [SG4FreeWidth.face,ite_true,ite_eq_right h]
      exact hpos.ne' (hE.symm.trans he)
    have hRw : R ≤ S := by dsimp [R]; linarith [(hsup i).1,(hsup j).2]
    have heq : S = R := by
      by_contra he
      have hstrict := pow_lt_pow_left₀ (inv_lt_inv₀ hS hR |>.mpr
        (lt_of_le_of_ne hRw (fun e ↦ he e.symm))) (inv_nonneg.mpr hS.le) hn.ne'
      have heq : S⁻¹ ^ n = R⁻¹ ^ n := by
        rw [← hU,← hF,← hE]
        simp only [SG4FreeWidth.face,ite_true,ite_eq_left hsup]
      exact hstrict.ne heq
    exact ⟨rfl,heq,hsup⟩
  · intro hmf
    have hlog : 0 < -1-log m := by
      have h := log_lt_log hm hmf
      rw [log_exp] at h
      linarith
    have hF : F = H := max_eq_right (hUH.mpr hmf).le
    have ht0 : 0 < t := by
      by_contra! h
      have ht' : t = 0 := le_antisymm h ht.1
      subst t
      have hsup : ∀ k, x k ∈ SG4FreeWidth.support (c,S,0,z) := by
        by_contra h
        have he : SG4FreeWidth.face x (c,S,0,z) = 0 := by
          simp only [SG4FreeWidth.face,ite_true,ite_eq_right h]
        exact hpos.ne' (hE.symm.trans he)
      have hRS : R ≤ S := by dsimp [R]; linarith [(hsup i).1,(hsup j).2]
      have hface : F ≤ U := by
        rw [hU,← hE,SG4FreeWidth.face]
        simp only [ite_true,ite_eq_left hsup]
        exact pow_le_pow_left₀ (inv_nonneg.mpr hS.le) (inv_anti₀ hR hRS) _
      rw [hF] at hface
      exact (hUH.mpr hmf).not_ge hface
    have ht1 : t = 1 := by
      by_contra h
      have hlt : t < 1 := lt_of_le_of_ne ht.2 h
      have hprof : profileHeight n R m t < H := by
        unfold H profileHeight
        rw [h₁]
        apply exp_lt_exp.mpr
        apply mul_lt_mul_of_pos_left _ hn'
        linarith [shape_profile_chord m ht,mul_lt_mul_of_pos_right hlt hlog]
      exact (hhalf ht0).not_gt (by rw [hE,hF]; exact hprof)
    refine ⟨ht1,?_⟩
    subst t
    rcases hfaceBound ht0 with ⟨rfl,h⟩ | ⟨rfl,h⟩
    · have hda : d ≤ a := by
        by_contra h'
        have he : m = a/(n : ℝ) := by simp only [m,min_eq_left (le_of_not_ge h')]
        have h'': m < d/(n : ℝ) := by rw [he]; exact div_lt_div_of_pos_right (lt_of_not_ge h') hn'
        exact h.not_gt (by rw [hE,hF]; exact profile_anti hn R ht0 hm h'')
      have he : m = d/(n : ℝ) := by simp only [m,min_eq_right hda]
      have hx' (k : Fin n) : x i ≤ x k := by rcases hx k with h | h <;> simp only [h,hij.le,le_refl]
      have hbest := rightHalf_join_best x i hS ht0 hx' c
      have htop : rightHalf x (x i) S 1 ≤ H := by
        change _ ≤ profileHeight n R m 1
        rw [he]
        exact right_half_bound x hij hS ht0
      have hval : rightHalf x c S 1 = H := by
        simpa only [SG4FreeWidth.face,ite_eq_right ht0.ne',ite_true,hF] using hE
      exact Or.inl ⟨hbest.2.mp (le_antisymm hbest.1 (htop.trans_eq hval.symm)),rfl,hda⟩
    · have had : a ≤ d := by
        by_contra h'
        have he : m = d/(n : ℝ) := by simp only [m,min_eq_right (le_of_not_ge h')]
        have h'': m < a/(n : ℝ) := by rw [he]; exact div_lt_div_of_pos_right (lt_of_not_ge h') hn'
        exact h.not_gt (by rw [hE,hF]; exact profile_anti hn R ht0 hm h'')
      have he : m = a/(n : ℝ) := by simp only [m,min_eq_left had]
      have hx' (k : Fin n) : x k ≤ x j := by rcases hx k with h | h <;> simp only [h,hij.le,le_refl]
      have hbest := leftHalf_join_best x j hS ht0 hx' c
      have htop : leftHalf x (x j) S 1 ≤ H := by
        change _ ≤ profileHeight n R m 1
        rw [he]
        exact left_half_bound x hij hS ht0
      have hneg : (-1 : ℝ) ≠ 1 := by norm_num
      have hval : leftHalf x c S 1 = H := by
        simpa only [SG4FreeWidth.face,ite_eq_right ht0.ne',ite_eq_right hneg,hF] using hE
      exact Or.inr ⟨hbest.2.mp (le_antisymm hbest.1 (htop.trans_eq hval.symm)),rfl,had⟩

/-- All-free SGED failure on the fitted shape domain. Constants
collapse. Otherwise unattained likelihood is the strongest joint
boundary height, and a two-level sample has the exact mass threshold
and winning limiting shapes and joins. -/
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let E := SG4FreeWidth.face x
    let F := sSup (SG4Envelope.faceHeights D C E)
    ((∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (value x) D p) ∨
    ((∃ i j, x i ≠ x j) ∧
      ((¬ ∃ p ∈ D, IsMaxOn (value x) D p) →
        IsLUB (value x '' D) F ∧
          ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F))) ∧
    ∀ i j : Fin n, x i < x j → (∀ k, x k = x i ∨ x k = x j) →
      let R := x j-x i
      let a := count x (x i)
      let d := count x (x j)
      let m := min a d/(n : ℝ)
      let U := profileHeight n R m 0
      let H := profileHeight n R m 1
      IsLUB (value x '' D) (max U H) ∧ (∀ p ∈ D, value x p < max U H) ∧
        (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m) ∧
        ∀ (p : ℕ → Chart) b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (value x ∘ p) atTop (𝓝 (max U H)) →
          ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
            ∀ k, x k ∈ SG4FreeWidth.support b) ∧
          ((m < exp (-1)) → b.2.2.1 = 1 ∧
            ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d))) := by
  intro D C E F
  constructor
  · rcases SG4FreeWidth.allFree_criterion_failure hn x with h | ⟨h,_,_,hF⟩
    · exact Or.inl h
    · exact Or.inr ⟨h,hF⟩
  · intro i j hij hx R a d m U H
    obtain ⟨hF,hlt,hlo,hhi⟩ := two_level_escape x hij hx
    refine ⟨?_,fun q hq ↦ hlt q hq.1,hlo,hhi,?_⟩
    · simpa only [D,all_free_none] using hF
    · intro p b hp hb
      exact two_level_winners x hij hx p b (fun k ↦ (hp k).1) hb

end
end UnivariateML.SG4TwoLevel
end
