module

public import UnivariateML.Family.SG4HeldSdSkew
public import UnivariateML.Family.SG4FreeWidth

set_option linter.style.header false

/-! # SGED with standard deviation held and skew free -/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.SG4HeldSd

open SG4Chart
open SG4HeldSdSkew (count count_pos sum_levels contactHeight)

noncomputable section

def domain (σ : ℝ) : Set Chart := finite ∩ heldSd σ

def limitDomain (σ : ℝ) : Set Chart := closedShapeSkew ∩ heldSd σ

def uniformHeight (S R A B : ℝ) (n : ℕ) : ℝ :=
  if R < S then S⁻¹ ^ n
  else if R = S then S⁻¹ ^ n * exp (-(min A B * exp (-eulerMascheroniConstant)))
  else 0

def faceBound {n : ℕ} (x : Fin n → ℝ) (U : ℝ) (p : Chart) : ℝ :=
  if p.2.2.1 = 0 then U
  else if p.2.2.2 = 1 then rightHalf x p.1 p.2.1 p.2.2.1
  else leftHalf x p.1 p.2.1 p.2.2.1

private theorem eps_limit :
    Tendsto (fun j : ℕ ↦ ((j : ℝ)+2)⁻¹) atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp
    (tendsto_atTop_add_const_right atTop (2 : ℝ) tendsto_natCast_atTop_atTop)

private theorem eps_bounds (j : ℕ) : ((j : ℝ)+2)⁻¹ ∈ Ioo (0 : ℝ) 1 := by
  have h : (1 : ℝ) < (j : ℝ)+2 := by linarith [Nat.cast_nonneg (α := ℝ) j]
  exact ⟨inv_pos.mpr (zero_lt_one.trans h),inv_lt_one_of_one_lt₀ h⟩

private theorem shape_zero_power :
    Tendsto (fun t : ℝ ↦ (sqrt 3*dispersion t 0)^(1/t)) (𝓝[>] 0)
      (𝓝 (exp (-eulerMascheroniConstant))) := by
  have h := SG3Uniform.fixed_skew_contact (z := 0) (by norm_num)
  change Tendsto (fun t : ℝ ↦ ((sqrt 3*dispersion t 0+2*moment 2 t*0)/(1+0))^(1/t))
    (𝓝[>] 0) (𝓝 (exp (-eulerMascheroniConstant))) at h
  simpa only [mul_zero,add_zero,div_one] using h

/-- At exact range contact, a count bounded by both counts divided by
their current weights gives a lower bound for the joint contact loss.
The bound permits arbitrary movement of both join and skew. -/
theorem contact_upper {n : ℕ} (x : Fin n → ℝ) {σ c z κ : ℝ} (hσ : 0 < σ) (hκ : 0 ≤ κ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) {p : ℕ → Chart}
    (hp : ∀ k, p k ∈ domain σ) (hl : Tendsto p atTop (𝓝 (c,2*sqrt 3*σ,0,z)))
    (hcount : ∀ᶠ k in atTop,
      κ*((1-(p k).2.2.2)/2) ≤ count x (x i) ∧
      κ*((1+(p k).2.2.2)/2) ≤ count x (x j)) :
    ∀ A > (2*sqrt 3*σ)⁻¹ ^ n * exp (-(κ*exp (-eulerMascheroniConstant))),
      ∀ᶠ k in atTop, value x (p k) < A := by
  let S₀ := 2*sqrt 3*σ
  have hS₀ : 0 < S₀ := by dsimp [S₀]; positivity
  have hne : x i ≠ x j := by intro h; rw [h,sub_self] at hspan; exact hS₀.ne' hspan.symm
  have hlow : x i ≤ x j := (sub_pos.mp (hspan.symm ▸ hS₀)).le
  let t (k : ℕ) := (p k).2.2.1
  let z' (k : ℕ) := (p k).2.2.2
  let S (k : ℕ) := (p k).2.1
  have ht : Tendsto t atTop (𝓝 0) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hl
  have ht' : Tendsto t atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨ht,.of_forall fun j ↦ (hp j).1.2.2.1.1⟩
  have hw : Tendsto S atTop (𝓝 S₀) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hl
  have hΓ : Tendsto (fun j ↦ normalizer (t j)) atTop (𝓝 1) := normalizer_limit_zero.comp ht
  have hpeak := ((hw.mul hΓ).inv₀ (mul_pos hS₀ one_pos).ne').pow n
  rw [mul_one] at hpeak
  have hpow := ((shape_zero_power.comp ht').const_mul κ).neg.rexp
  intro A hA
  filter_upwards [(hpeak.mul hpow).eventually (gt_mem_nhds hA),hcount] with k hk hk'
  refine lt_of_le_of_lt ?_ hk
  have hfinite := (hp k).1
  have ht₀ : 0 < t k := hfinite.2.2.1.1
  have hS : 0 < S k := hfinite.2.1
  have hz := hfinite.2.2.2
  have hW := dispersion_pos ht₀.le (z' k)
  have hratio : (x j-x i)/S k = sqrt 3*dispersion (t k) (z' k) := by
    rw [hspan]
    have hhd : S k*dispersion (t k) (z' k)/2 = σ := (hp k).2
    apply (div_eq_iff hS.ne').mpr
    linear_combination -2*sqrt 3*hhd
  let loss (a : ℝ) := ratio a (p k).1 (S k) (z' k)^(1/t k)
  have hL : 0 ≤ loss (x i) := rpow_nonneg (ratio_nonneg hS hz) _
  have hR : 0 ≤ loss (x j) := rpow_nonneg (ratio_nonneg hS hz) _
  have hb : κ*(sqrt 3*dispersion (t k) 0)^(1/t k) ≤ ∑ l, loss (x l) := by
    calc
      _ ≤ κ*((x j-x i)/S k)^(1/t k) := by
        apply mul_le_mul_of_nonneg_left _ hκ
        rw [hratio]
        exact rpow_le_rpow (mul_nonneg (sqrt_nonneg _) (dispersion_pos ht₀.le 0).le)
          (mul_le_mul_of_nonneg_left (dispersion_symm_le ht₀.le _) (sqrt_nonneg _))
          (one_div_pos.mpr ht₀).le
      _ ≤ κ*(((1-z' k)/2)*loss (x i)+((1+z' k)/2)*loss (x j)) :=
        mul_le_mul_of_nonneg_left (extreme_pair_bound hlow hS hfinite.2.2.1 hz) hκ
      _ ≤ count x (x i)*loss (x i)+count x (x j)*loss (x j) := by
        rw [mul_add,← mul_assoc,← mul_assoc]
        exact add_le_add (mul_le_mul_of_nonneg_right hk'.1 hL)
          (mul_le_mul_of_nonneg_right hk'.2 hR)
      _ ≤ _ := by
        classical
        rw [sum_levels x hne loss]
        exact le_add_of_nonneg_right (Finset.sum_nonneg fun l _ ↦ rpow_nonneg (ratio_nonneg hS hz) _)
  unfold value likelihood
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg hb))
    (pow_nonneg (inv_nonneg.mpr (mul_pos hS (Gamma_pos_of_pos (by positivity [ht₀]))).le) _)

private noncomputable def countPenalty (A B w : ℝ) :=
  (A/w)^w * (B/(1-w))^(1-w)

private theorem countPenalty_tendsto_zero {A B : ℝ} (hA : 0 < A) (_hB : 0 < B) :
    Tendsto (countPenalty A B) (𝓝[>] 0) (𝓝 B) := by
  have hAlog : Tendsto (fun w : ℝ ↦ w*log A) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa only [zero_mul] using h.mul_const (log A)
  have hwlog : Tendsto (fun w : ℝ ↦ w*log w) (𝓝[>] 0) (𝓝 0) := by
    simpa only [rpow_one,mul_comm] using tendsto_log_mul_rpow_nhdsGT_zero zero_lt_one
  have hleft : Tendsto (fun w : ℝ ↦ (A/w)^w) (𝓝[>] 0) (𝓝 1) := by
    have h := hAlog.sub hwlog
    rw [sub_zero] at h
    have h' : Tendsto (fun w : ℝ ↦ exp (w*log A-w*log w)) (𝓝[>] 0) (𝓝 1) := by
      simpa only [exp_zero,Function.comp_def] using (continuous_exp.continuousAt.tendsto.comp h)
    apply h'.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with w hw
    rw [rpow_def_of_pos (div_pos hA hw),log_div hA.ne' (ne_of_gt hw)]
    congr 1
    ring
  have hpos : ContinuousAt (fun w : ℝ ↦ (B/(1-w))^(1-w)) 0 := by
    apply (continuousAt_rpow _ (Or.inr (by norm_num : (0:ℝ) < 1-0))).comp₂
    · fun_prop (disch := norm_num)
    · fun_prop
  have hright := hpos.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  rw [sub_zero,div_one,rpow_one] at hright
  unfold countPenalty
  simpa only [one_mul] using hleft.mul hright

private theorem contact_height_tendsto {S A B : ℝ} {n : ℕ} (hA : 0 < A) (hB : 0 < B) :
    Tendsto (fun w ↦ contactHeight S w A B n) (𝓝[>] 0)
      (𝓝 (S⁻¹ ^ n * exp (-(B*exp (-eulerMascheroniConstant))))) := by
  have h := ((countPenalty_tendsto_zero hA hB).mul_const (exp (-eulerMascheroniConstant))).neg.rexp
    |>.const_mul (S⁻¹ ^ n)
  apply h.congr
  intro w
  unfold countPenalty contactHeight
  congr 2
  ring

/-- At exact width contact, each endpoint skew is reachable with the
limiting penalty of the broad-side extreme alone. -/
theorem contact_faces_reach {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) (hx : ∀ l, x l ∈ Icc (x i) (x j)) :
    let S := 2*sqrt 3*σ
    let A := count x (x i)
    let B := count x (x j)
    SG4Envelope.Reaches (domain σ) (value x) (x i,S,0,1)
      (S⁻¹ ^ n * exp (-(B*exp (-eulerMascheroniConstant)))) ∧
    SG4Envelope.Reaches (domain σ) (value x) (x j,S,0,-1)
      (S⁻¹ ^ n * exp (-(A*exp (-eulerMascheroniConstant)))) := by
  intro S A B
  let u (k : ℕ) := ((k : ℝ)+2)⁻¹
  have hu : Tendsto u atTop (𝓝 0) := eps_limit
  have hu' : Tendsto u atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hu,.of_forall fun k ↦ (eps_bounds k).1⟩
  have hu₀ (k : ℕ) : u k ∈ Ioo (0 : ℝ) 1 := eps_bounds k
  have hA : 0 < A := count_pos x i
  have hB : 0 < B := count_pos x j
  have h (w : ℝ) (hw : w ∈ Ioo (0 : ℝ) 1) :
      SG4Envelope.Reaches (domain σ) (value x) (x i+S*w,S,0,1-2*w)
        (contactHeight S w A B n) := by
    have hz : 1-2*w ∈ Ioo (-1 : ℝ) 1 := ⟨by linarith [hw.2],by linarith [hw.1]⟩
    obtain ⟨p,hp,hc,hf⟩ := SG4HeldSdSkew.contact_reaches x hσ hz hspan hx
    have he : (1-(1-2*w))/2 = w := by ring
    rw [he] at hc hf
    exact ⟨p,fun k ↦ (hp k).1,hc,hf⟩
  constructor
  · have hc : Tendsto (fun k ↦ x i+S*u k) atTop (𝓝 (x i)) := by
      simpa only [mul_zero,add_zero] using (hu.const_mul S).const_add (x i)
    have hz : Tendsto (fun k ↦ 1-2*u k) atTop (𝓝 1) := by
      simpa only [mul_zero,sub_zero] using (hu.const_mul 2).const_sub 1
    exact SG4Envelope.reaches_limit
      (hc.prodMk_nhds (tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz)))
      ((contact_height_tendsto (S := S) (n := n) hA hB).comp hu')
      (fun k ↦ h (u k) (hu₀ k))
  · have hw : Tendsto (fun k ↦ 1-u k) atTop (𝓝 1) := by
      simpa only [sub_zero] using hu.const_sub 1
    have hc : Tendsto (fun k ↦ x i+S*(1-u k)) atTop (𝓝 (x j)) := by
      have e : x i+S = x j := by dsimp [S]; linarith
      simpa only [mul_one,e] using (hw.const_mul S).const_add (x i)
    have hz : Tendsto (fun k ↦ 1-2*(1-u k)) atTop (𝓝 (-1)) := by
      convert (hw.const_mul 2).const_sub 1 using 1; norm_num
    have hval := ((contact_height_tendsto (S := S) (n := n) hB hA).comp hu').congr (fun k ↦ by
      change contactHeight S (u k) B A n = contactHeight S (1-u k) A B n
      unfold contactHeight
      rw [show 1-(1-u k)=u k by ring]
      congr 2
      ring)
    exact SG4Envelope.reaches_limit
      (hc.prodMk_nhds (tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz)))
      hval (fun k ↦ h (1-u k) ⟨sub_pos.mpr (hu₀ k).2,by linarith [(hu₀ k).1]⟩)

private theorem fixed_width_path {n : ℕ} (x : Fin n → ℝ) {σ c : ℝ} (hσ : 0 < σ)
    (hx : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)/2) (c+(2*sqrt 3*σ)/2)) :
    SG4Envelope.Reaches (domain σ) (value x) (c,2*sqrt 3*σ,0,0) ((2*sqrt 3*σ)⁻¹ ^ n) := by
  let t (k : ℕ) := ((k : ℝ)+2)⁻¹
  let S (k : ℕ) := sdWidth σ (t k) 0
  let p (k : ℕ) : Chart := (c,S k,t k,0)
  have hp (k : ℕ) : p k ∈ domain σ := by
    refine ⟨⟨mem_univ _,sdWidth_pos hσ (eps_bounds k).1.le 0,
      ⟨(eps_bounds k).1,(eps_bounds k).2.le⟩,by norm_num⟩,?_⟩
    exact (heldSd_width (p := p k) (eps_bounds k).1.le).mpr rfl
  have ht : Tendsto (fun k ↦ (t k,(0:ℝ))) atTop (𝓝 (0,0)) :=
    eps_limit.prodMk_nhds tendsto_const_nhds
  have hS := (continuous_sdWidth (σ := σ) (le_refl (0 : ℝ))).tendsto.comp ht
  have hs : Tendsto p atTop (𝓝 (c,2*sqrt 3*σ,0,0)) := by
    rw [show 2*sqrt 3*σ = sdWidth σ 0 0 from (sdWidth_zero σ 0).symm]
    exact tendsto_const_nhds.prodMk_nhds (hS.prodMk_nhds (eps_limit.prodMk_nhds tendsto_const_nhds))
  have hsup : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)*((1-0)/2)) (c+(2*sqrt 3*σ)*((1+0)/2)) := by
    simpa only [sub_zero,add_zero,div_eq_mul_inv,one_mul] using hx
  exact ⟨p,hp,hs,uniform_strict_trace x (by positivity) (by norm_num)
    (.of_forall fun k ↦ (hp k).1) hs hsup⟩

private theorem half_path {n : ℕ} (x : Fin n → ℝ) {σ c t z : ℝ} (hσ : 0 < σ)
    (ht : t ∈ Ioc (0 : ℝ) 1) (hz : z = 1 ∨ z = -1) :
    let S := sdWidth σ t z
    ((z = 1 ∧ ∀ i, c ≤ x i) → SG4Envelope.Reaches (domain σ) (value x) (c,S,t,z)
      (rightHalf x c S t)) ∧
    ((z = -1 ∧ ∀ i, x i ≤ c) → SG4Envelope.Reaches (domain σ) (value x) (c,S,t,z)
      (leftHalf x c S t)) := by
  intro S
  let z' (k : ℕ) := z*(1-((k : ℝ)+2)⁻¹)
  let s (k : ℕ) := sdWidth σ t (z' k)
  let p (k : ℕ) : Chart := (c,s k,t,z' k)
  have hzi (k : ℕ) : z' k ∈ Ioo (-1 : ℝ) 1 := by
    rcases eps_bounds k with ⟨hl,hu⟩
    rcases hz with rfl | rfl <;> dsimp [z'] <;> constructor <;> linarith
  have hp (k : ℕ) : p k ∈ domain σ :=
    ⟨⟨mem_univ _,sdWidth_pos hσ ht.1.le _,ht,hzi k⟩,
      (heldSd_width (p := p k) ht.1.le).mpr rfl⟩
  have hz' : Tendsto z' atTop (𝓝 z) := by
    simpa only [sub_zero,mul_one] using (eps_limit.const_sub 1).const_mul z
  have hpair : Tendsto (fun k ↦ (t,z' k)) atTop (𝓝 (t,z)) :=
    tendsto_const_nhds.prodMk_nhds hz'
  have hs : Tendsto s atTop (𝓝 S) :=
    (continuous_sdWidth (σ := σ) ht.1.le).tendsto.comp hpair
  have hcl : Tendsto p atTop (𝓝 (c,S,t,z)) :=
    tendsto_const_nhds.prodMk_nhds (hs.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz'))
  have hS : 0 < S := sdWidth_pos hσ ht.1.le z
  constructor
  · rintro ⟨rfl,hx⟩
    exact ⟨p,hp,hcl,rightHalf_trace x hS ht.1 hx hs tendsto_const_nhds hz'
      (.of_forall fun k ↦ (hp k).1)⟩
  · rintro ⟨rfl,hx⟩
    exact ⟨p,hp,hcl,leftHalf_trace x hS ht.1 hx hs tendsto_const_nhds hz'
      (.of_forall fun k ↦ (hp k).1)⟩

private theorem face_upper {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (i j : Fin n) (p : ℕ → Chart) (b : Chart)
    (hb : b ∈ limitDomain σ \ domain σ) (hp : ∀ k, p k ∈ domain σ)
    (hl : Tendsto p atTop (𝓝 b)) :
    ∀ A > faceBound x (uniformHeight (2*sqrt 3*σ) (x j-x i) (count x (x i)) (count x (x j)) n) b,
      ∀ᶠ k in atTop, value x (p k) < A := by
  rcases b with ⟨c,S,t,z⟩
  have hC := hb.1.1
  have hS : 0 < S := hC.2.1
  have ht : t ∈ Icc (0 : ℝ) 1 := hC.2.2.1
  have hz : z ∈ Icc (-1 : ℝ) 1 := hC.2.2.2
  have hf (j : ℕ) : p j ∈ finite := (hp j).1
  rcases ht.1.eq_or_lt with he | ht'
  · subst t
    have hwidth := (heldSd_width (p := (c,S,0,z)) (le_refl (0 : ℝ))).mp hb.1.2
    change S = sdWidth σ 0 z at hwidth
    rw [sdWidth_zero] at hwidth
    subst S
    let S := 2*sqrt 3*σ
    intro A hA
    by_cases hR : x j-x i < S
    · have hl' : S⁻¹ ^ n < A := by
        simpa only [faceBound,ite_true,uniformHeight,S,ite_eq_left hR] using hA
      exact uniform_peak_upper x hS hf hl A hl'
    · by_cases he : x j-x i = S
      · let m := min (count x (x i)) (count x (x j))
        have hm : 0 < m := lt_min (count_pos x i) (count_pos x j)
        have hA' : S⁻¹ ^ n*exp (-(m*exp (-eulerMascheroniConstant))) < A := by
          simpa only [faceBound,ite_true,uniformHeight,S,ite_eq_right hR,ite_eq_left he] using hA
        refine contact_upper x hσ hm.le he hp hl (.of_forall fun k ↦ ?_) A hA'
        have hz' := (hf k).2.2.2
        constructor
        · exact (mul_le_of_le_one_right hm.le (by linarith [hz'.1])).trans (min_le_left _ _)
        · exact (mul_le_of_le_one_right hm.le (by linarith [hz'.2])).trans (min_le_right _ _)
      · have hA' : 0 < A := by
          simpa only [faceBound,ite_true,uniformHeight,S,ite_eq_right hR,ite_eq_right he] using hA
        have hR' : S < x j-x i := lt_of_le_of_ne (le_of_not_gt hR) (Ne.symm he)
        rcases lt_or_ge (c+S*((1+z)/2)) (x j) with h | h
        · exact (uniform_outside_right x hS hz hf hl j h).eventually (gt_mem_nhds hA')
        · have h' : x i < c-S*((1-z)/2) := by nlinarith only [hR',h]
          exact (uniform_outside_left x hS hz hf hl i h').eventually (gt_mem_nhds hA')
  · rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz with rfl | rfl | h
    · have hneg : (-1 : ℝ) ≠ 1 := by norm_num
      simpa only [faceBound,ite_eq_right ht'.ne',ite_eq_right hneg] using
        leftHalf_envelope_upper x hS ht' hf hl
    · simpa only [faceBound,ite_eq_right ht'.ne',ite_true] using rightHalf_envelope_upper x hS ht' hf hl
    · exact (hb.2 ⟨⟨mem_univ _,hS,⟨ht',ht.2⟩,h⟩,hb.1.2⟩).elim

private theorem positive_half {n : ℕ} (x : Fin n → ℝ) {σ U : ℝ} (hσ : 0 < σ)
    {b : Chart} (hb : b ∈ limitDomain σ \ domain σ) (ht : b.2.2.1 ≠ 0)
    (hpos : 0 < faceBound x U b) :
    SG4Envelope.Reaches (domain σ) (value x) b (faceBound x U b) := by
  classical
  rcases b with ⟨c,S,t,z⟩
  have hC := hb.1.1
  have ht' : t ∈ Ioc (0 : ℝ) 1 := ⟨lt_of_le_of_ne hC.2.2.1.1 ht.symm,hC.2.2.1.2⟩
  have hS : S = sdWidth σ t z := (heldSd_width (p := (c,S,t,z)) ht'.1.le).mp hb.1.2
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hC.2.2.2 with rfl | rfl | h
  · have hneg : (-1 : ℝ) ≠ 1 := by norm_num
    have hx : ∀ l, -c ≤ -x l := by
      by_contra hh
      simp only [faceBound,ite_eq_right ht,ite_eq_right hneg,leftHalf,rightHalf,
        ite_eq_right hh,lt_irrefl] at hpos
    simpa only [hS,faceBound,ite_eq_right ht,ite_eq_right hneg] using
      (half_path x hσ ht' (Or.inr rfl)).2 ⟨rfl,fun l ↦ neg_le_neg_iff.mp (hx l)⟩
  · have hx : ∀ l, c ≤ x l := by
      by_contra hh
      simp only [faceBound,ite_eq_right ht,ite_true,rightHalf,ite_eq_right hh,lt_irrefl] at hpos
    simpa only [hS,faceBound,ite_eq_right ht,ite_true] using
      (half_path x hσ ht' (Or.inl rfl)).1 ⟨rfl,hx⟩
  · exact (hb.2 ⟨⟨mem_univ _,hC.2.1,ht',h⟩,hb.1.2⟩).elim

private theorem strict_uniform_interval {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} {i j : Fin n}
    (hx : ∀ k, x k ∈ Icc (x i) (x j)) (hr : x j-x i < 2*sqrt 3*σ) :
    let c := (x i+x j)/2
    ∀ k, x k ∈ Ioo (c-(2*sqrt 3*σ)/2) (c+(2*sqrt 3*σ)/2) := by
  intro c k
  exact ⟨by dsimp [c]; linarith [(hx k).1],by dsimp [c]; linarith [(hx k).2]⟩

private theorem benchmark_lower {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hx : ∀ k, x k ∈ Icc (x i) (x j))
    (hpos : ∃ p ∈ domain σ, 0 < value x p) :
    ∀ M, (∀ y ∈ domain σ, value x y ≤ M) →
      uniformHeight (2*sqrt 3*σ) (x j-x i) (count x (x i)) (count x (x j)) n ≤ M := by
  intro M hM
  by_cases h : x j-x i < 2*sqrt 3*σ
  · obtain ⟨p,hp,_,hv⟩ := fixed_width_path x hσ (strict_uniform_interval x hx h)
    simpa only [uniformHeight,ite_eq_left h] using le_of_tendsto hv (.of_forall fun k ↦ hM (p k) (hp k))
  · by_cases he : x j-x i = 2*sqrt 3*σ
    · rw [uniformHeight,ite_eq_right h,ite_eq_left he]
      obtain ⟨hR,hL⟩ := contact_faces_reach x hσ he hx
      by_cases hh : count x (x i) ≤ count x (x j)
      · obtain ⟨p,hp,_,hv⟩ := hL
        simpa only [min_eq_left hh] using le_of_tendsto hv (.of_forall fun k ↦ hM (p k) (hp k))
      · obtain ⟨p,hp,_,hv⟩ := hR
        simpa only [min_eq_right (le_of_not_ge hh)] using le_of_tendsto hv (.of_forall fun k ↦ hM (p k) (hp k))
    · obtain ⟨p,hp,hp'⟩ := hpos
      simpa only [uniformHeight,ite_eq_right h,ite_eq_right he] using hp'.le.trans (hM p hp)

private theorem compare {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    let U := uniformHeight (2*sqrt 3*σ) (x j-x i) (count x (x i)) (count x (x j)) n
    let D := domain σ
    let C := limitDomain σ
    let f := value x
    let E := faceBound x U
    let F := sSup (SG4Envelope.faceHeights D C E)
    IsLUB (SG4Envelope.faceHeights D C E) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F) := by
  intro U D C f E F
  have hpos : ∃ p ∈ D, 0 < f p := by
    let p : Chart := (0,sdWidth σ 1 0,1,0)
    have hw := sdWidth_pos hσ (show 0 ≤ (1 : ℝ) by norm_num) 0
    have hf : p ∈ finite := ⟨mem_univ _,hw,by norm_num,by norm_num⟩
    have hΓ : 0 < normalizer 1 := Gamma_pos_of_pos (by positivity)
    exact ⟨p,⟨hf,(heldSd_width (p := p) hf.2.2.1.1.le).mpr rfl⟩,
      mul_pos (pow_pos (inv_pos.mpr (mul_pos hw hΓ)) _) (exp_pos _)⟩
  apply SG4Envelope.compare_faces (D := D) (C := C) (f := f) (E := E)
    ((continuous_value x).mono fun _ h ↦ h.1) hpos ?_ (face_upper x hσ i j) ?_
  · intro a ha
    obtain ⟨K,hK,hKC,hKD⟩ := heldSd_superlevel hn x hσ ha
    refine ⟨K ∩ closure D,hK.inter_right isClosed_closure,?_,
      fun p hp ↦ ⟨hKD hp,subset_closure hp.1⟩⟩
    intro b hb
    obtain ⟨p,hp,hl⟩ := mem_closure_iff_seq_limit.mp hb.2
    exact ⟨hKC hb.1,heldSd_preserved (fun k ↦ (hp k).1) (fun k ↦ (hp k).2) hl⟩
  · intro b hb M hM
    by_cases ht : b.2.2.1 = 0
    · have h : E b = U := by simp only [E,faceBound,ite_eq_left ht]
      rw [h]
      exact benchmark_lower x hσ hx hpos M hM
    · by_cases hB : 0 < E b
      · obtain ⟨p,hp,_,hv⟩ := positive_half x hσ hb ht hB
        exact le_of_tendsto hv (.of_forall fun k ↦ hM (p k) (hp k))
      · obtain ⟨p,hp,hv⟩ := hpos
        exact (le_of_not_gt hB).trans (hv.le.trans (hM p hp))

private theorem uniform_winners {n : ℕ} (x : Fin n → ℝ) {σ c z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Icc (-1 : ℝ) 1) {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ)
    {p : ℕ → Chart} (hp : ∀ k, p k ∈ domain σ)
    (hl : Tendsto p atTop (𝓝 (c,2*sqrt 3*σ,0,z)))
    (hv : Tendsto (value x ∘ p) atTop
      (𝓝 ((2*sqrt 3*σ)⁻¹ ^ n * exp (-(min (count x (x i)) (count x (x j)) *
        exp (-eulerMascheroniConstant)))))) :
    (z = 1 ∧ c = x i ∧ count x (x j) ≤ count x (x i)) ∨
      (z = -1 ∧ c = x j ∧ count x (x i) ≤ count x (x j)) := by
  let S := 2*sqrt 3*σ
  have hS : 0 < S := by dsimp [S]; positivity
  let a := count x (x i)
  let b := count x (x j)
  let m := min a b
  let w := (1-z)/2
  let U := S⁻¹ ^ n*exp (-(m*exp (-eulerMascheroniConstant)))
  have hw : 0 ≤ w := by dsimp [w]; linarith [hz.2]
  have hw₁ : w ≤ 1 := by dsimp [w]; linarith [hz.1]
  have ha : 0 < a := count_pos x i
  have hb : 0 < b := count_pos x j
  have hm : 0 < m := lt_min ha hb
  have hs := uniform_support x hS hz (fun k ↦ (hp k).1) hl
    (mul_pos (pow_pos (inv_pos.mpr hS) _) (exp_pos _) : 0 < U) hv
  have hjoin : c = x i+S*w := by
    have h₁ := (hs i).1
    have h₂ := (hs j).2
    dsimp [w,S] at *
    nlinarith only [h₁,h₂,hspan]
  have hnot (h₁ : m*w < a) (h₂ : m*(1-w) < b) : False := by
    let d := min (a-m*w) (b-m*(1-w))/2
    have hd : 0 < d := half_pos (lt_min (sub_pos.mpr h₁) (sub_pos.mpr h₂))
    let kappa := m+d
    have hk : m < kappa := lt_add_of_pos_right m hd
    have hk₁ : kappa*w < a := by
      have hgap : 2*d ≤ a-m*w := by dsimp only [d]; linarith [min_le_left (a-m*w) (b-m*(1-w))]
      dsimp [kappa]
      nlinarith only [hgap,hd,mul_nonneg hd.le (sub_nonneg.mpr hw₁)]
    have hk₂ : kappa*(1-w) < b := by
      have hgap : 2*d ≤ b-m*(1-w) := by dsimp only [d]; linarith [min_le_right (a-m*w) (b-m*(1-w))]
      dsimp [kappa]
      nlinarith only [hgap,hd,mul_nonneg hd.le hw]
    have hz' : Tendsto (fun k ↦ (p k).2.2.2) atTop (𝓝 z) :=
      (continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hl
    have hw' : Tendsto (fun k ↦ (1-(p k).2.2.2)/2) atTop (𝓝 w) := (hz'.const_sub 1).div_const 2
    have hw'' : Tendsto (fun k ↦ (1+(p k).2.2.2)/2) atTop (𝓝 (1-w)) := by
      have he : (1+z)/2 = 1-w := by dsimp [w]; ring
      simpa only [he] using (hz'.const_add 1).div_const 2
    let V := S⁻¹ ^ n*exp (-(kappa*exp (-eulerMascheroniConstant)))
    have hV : V < U := by
      apply mul_lt_mul_of_pos_left _ (pow_pos (inv_pos.mpr hS) _)
      exact exp_lt_exp.mpr (neg_lt_neg (mul_lt_mul_of_pos_right hk (exp_pos _)))
    obtain ⟨W,hW,hWU⟩ := exists_between hV
    have hcount : ∀ᶠ k in atTop,
        kappa*((1-(p k).2.2.2)/2) ≤ count x (x i) ∧
        kappa*((1+(p k).2.2.2)/2) ≤ count x (x j) :=
      (((hw'.const_mul kappa).eventually (gt_mem_nhds hk₁)).and
        ((hw''.const_mul kappa).eventually (gt_mem_nhds hk₂))).mono
          (fun _ h ↦ ⟨h.1.le,h.2.le⟩)
    obtain ⟨k,h₁,h₂⟩ := ((contact_upper x hσ (hm.le.trans hk.le) hspan hp hl hcount W hW).and
      (hv.eventually (lt_mem_nhds hWU))).exists
    exact h₁.not_gt h₂
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz with h | h | h
  · have hw0 : w = 1 := by dsimp [w]; rw [h]; norm_num
    refine Or.inr ⟨h,?_,?_⟩
    · rw [hjoin,hw0,mul_one]
      dsimp [S]
      linarith
    · by_contra hh
      have he : m = b := min_eq_right (le_of_lt (lt_of_not_ge hh))
      apply hnot <;> rw [hw0] <;> simp only [he,mul_one,sub_self,mul_zero]
      · exact lt_of_not_ge hh
      · exact hb
  · have hw0 : w = 0 := by dsimp [w]; rw [h]; norm_num
    refine Or.inl ⟨h,by rw [hjoin,hw0,mul_zero,add_zero],?_⟩
    by_contra hh
    have he : m = a := min_eq_left (le_of_lt (lt_of_not_ge hh))
    apply hnot <;> rw [hw0] <;> simp only [he,mul_zero,sub_zero,mul_one]
    · exact ha
    · exact lt_of_not_ge hh
  · have hwi : 0 < w ∧ w < 1 := ⟨by dsimp [w]; linarith [h.2],by dsimp [w]; linarith [h.1]⟩
    exact (hnot ((mul_lt_of_lt_one_right hm hwi.2).trans_le (min_le_left _ _))
      ((mul_lt_of_lt_one_right hm (by linarith [hwi.1])).trans_le (min_le_right _ _))).elim

/-- At held positive sd, attainment compares the finite witness with
the optimized width-uniform height and both shape-dependent half heights.
Without attainment, a uniform winner requires exact range contact and
the endpoint with the smaller broad-side count. -/
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let S := 2*sqrt 3*σ
      let a := count x (x i)
      let b := count x (x j)
      let U := uniformHeight S (x j-x i) a b n
      let D := domain σ
      let C := limitDomain σ
      let E := faceBound x U
      let f := value x
      let F := sSup (SG4Envelope.faceHeights D C E)
      IsLUB (SG4Envelope.faceHeights D C E) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) q, Tendsto p atTop (𝓝 q) →
          (∀ k, p k ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) →
          q ∈ C \ D ∧ E q = F ∧
            ((0 < q.2.2.1 ∧ ((q.2.2.2 = 1 ∧ q.1 = x i) ∨ (q.2.2.2 = -1 ∧ q.1 = x j))) ∨
              (x j-x i = S ∧
                ((q = (x i,S,0,1) ∧ b ≤ a) ∨ (q = (x j,S,0,-1) ∧ a ≤ b))))) := by
  let k₀ : Fin n := ⟨0,hn⟩
  have hne : (Finset.univ : Finset (Fin n)).Nonempty := ⟨k₀,Finset.mem_univ k₀⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image Finset.univ x hne
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ x hne
  have hx (k : Fin n) : x k ∈ Icc (x i) (x j) := ⟨hi k (Finset.mem_univ k),hj k (Finset.mem_univ k)⟩
  refine ⟨i,j,hx,?_⟩
  intro S a b U D C E f F
  obtain ⟨hF,hiff,hnot⟩ := compare hn x hσ hx
  refine ⟨hF,hiff,?_⟩
  intro hna
  obtain ⟨hlub,hcl⟩ := hnot hna
  have hFp : 0 < F := by
    let y : Chart := (0,sdWidth σ 1 0,1,0)
    have hw := sdWidth_pos hσ (show 0 ≤ (1 : ℝ) by norm_num) 0
    have hf : y ∈ finite := ⟨mem_univ _,hw,by norm_num,by norm_num⟩
    have hΓ : 0 < normalizer 1 := Gamma_pos_of_pos (by positivity)
    have hval : 0 < f y := mul_pos (pow_pos (inv_pos.mpr (mul_pos hw hΓ)) _) (exp_pos _)
    exact hval.trans_le (hlub.1 (mem_image_of_mem f ⟨hf,(heldSd_width (p := y) hf.2.2.1.1.le).mpr rfl⟩))
  refine ⟨hlub,?_⟩
  intro p q hq hp hv
  obtain ⟨hqC,hE⟩ := hcl p q hq hp hv
  refine ⟨hqC,hE,?_⟩
  rcases q with ⟨c,sw,t,z⟩
  have hC : (c,sw,t,z) ∈ closedShapeSkew := hqC.1.1
  have hz : z ∈ Icc (-1 : ℝ) 1 := hC.2.2.2
  have ht : t ∈ Icc (0 : ℝ) 1 := hC.2.2.1
  rcases ht.1.eq_or_lt with h | h
  · subst t
    right
    have hUF : U = F := by simpa only [E,faceBound,ite_true] using hE
    have hw : sw = S := ((heldSd_width (p := (c,sw,0,z)) (le_refl (0 : ℝ))).mp hqC.1.2).trans
      (sdWidth_zero σ z)
    subst sw
    have hR : x j-x i = S := by
      by_contra hre
      rcases lt_or_gt_of_ne hre with ho | ho
      · have hin := strict_uniform_interval x hx ho
        let c' := (x i+x j)/2
        obtain ⟨q,hq,hv₀⟩ := SG4HeldSdSkew.beats_uniform_inside hn x hσ
          (z := 0) (c := c') (by norm_num)
          (by simpa only [sub_zero,add_zero,div_eq_mul_inv,one_mul,c'] using hin)
        have hh : S⁻¹ ^ n = F := by simpa only [U,uniformHeight,ite_eq_left ho] using hUF
        exact hv₀.not_ge (hh ▸ hlub.1 (mem_image_of_mem f hq.1))
      · have hU : U = 0 := by simp only [U,uniformHeight,ite_eq_right ho.not_gt,ite_eq_right hre]
        exact hFp.ne' (hUF.symm.trans hU)
    refine ⟨hR,?_⟩
    have hUV : F = S⁻¹ ^ n*exp (-(min a b * exp (-eulerMascheroniConstant))) := by
      rw [← hUF]
      simp only [U,uniformHeight,hR,lt_irrefl,ite_false,ite_true]
    rw [hUV] at hv
    rcases uniform_winners x hσ hz hR hp hq hv with ⟨rfl,rfl,hm⟩ | ⟨rfl,rfl,hm⟩
    · exact Or.inl ⟨rfl,hm⟩
    · exact Or.inr ⟨rfl,hm⟩
  · left
    refine ⟨h,?_⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz with he | he | hi
    · subst z
      have hb : (x j,sw,t,-1) ∈ C \ D :=
        ⟨⟨hC,hqC.1.2⟩,fun hp ↦ (lt_irrefl _) hp.1.2.2.2.1⟩
      have hb' := hF.1 (mem_insert_of_mem 0 (mem_image_of_mem E hb))
      have hne : (-1 : ℝ) ≠ 1 := by norm_num
      have hL : leftHalf x (x j) sw t ≤ F := by
        simpa only [E,faceBound,ite_eq_right h.ne',ite_eq_right hne] using hb'
      have hL' : leftHalf x c sw t = F := by
        simpa only [E,faceBound,ite_eq_right h.ne',ite_eq_right hne] using hE
      have ho := leftHalf_join_best x j hC.2.1 h (fun k ↦ (hx k).2) c
      exact Or.inr ⟨rfl,ho.2.mp (le_antisymm ho.1 (hL.trans_eq hL'.symm))⟩
    · subst z
      have hb : (x i,sw,t,1) ∈ C \ D :=
        ⟨⟨hC,hqC.1.2⟩,fun hp ↦ (lt_irrefl _) hp.1.2.2.2.2⟩
      have hb' := hF.1 (mem_insert_of_mem 0 (mem_image_of_mem E hb))
      have hR : rightHalf x (x i) sw t ≤ F := by
        simpa only [E,faceBound,ite_eq_right h.ne',ite_true] using hb'
      have hR' : rightHalf x c sw t = F := by
        simpa only [E,faceBound,ite_eq_right h.ne',ite_true] using hE
      have ho := rightHalf_join_best x i hC.2.1 h (fun k ↦ (hx k).1) c
      exact Or.inl ⟨rfl,ho.2.mp (le_antisymm ho.1 (hR.trans_eq hR'.symm))⟩
    · exact (hqC.2 ⟨⟨mem_univ _,hC.2.1,⟨h,ht.2⟩,hi⟩,hqC.1.2⟩).elim

private theorem shape_spread_pos {t : ℝ} (ht : 0 < t) :
    0 < 3*moment 3 t-4*(moment 2 t)^2 := by
  let Δ (s : ℝ) := log (Gamma (1+s))+log (Gamma (1+3*s))-2*log (Gamma (1+2*s))
  have hn {s : ℝ} (hs : 0 ≤ s) : 0 ≤ Δ s := by
    obtain ⟨_,hv⟩ := convexOn_log_Gamma
    have h := hv (show 1+s ∈ Ioi (0 : ℝ) from by simp; positivity)
      (show 1+3*s ∈ Ioi (0 : ℝ) from by simp; positivity)
      (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
    simp only [Function.comp_apply,smul_eq_mul] at h
    rw [show 1/2*(1+s)+1/2*(1+3*s)=1+2*s by ring] at h
    dsimp [Δ]
    linarith
  have hg : 0 < Δ t :=
    (hn (half_pos ht).le).trans_lt (SG3Uniform.gamma_spread_strict
      (half_pos ht) ht (half_lt_self ht))
  have h₁ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
  have h₂ : 0 < normalizer (2*t) := Gamma_pos_of_pos (by positivity)
  have h₃ : 0 < normalizer (3*t) := Gamma_pos_of_pos (by positivity)
  have hprod : normalizer (2*t)^2 < normalizer t * normalizer (3*t) := by
    apply (log_lt_log_iff (sq_pos_of_pos h₂) (mul_pos h₁ h₃)).mp
    rw [log_pow,log_mul h₁.ne' h₃.ne']
    change 0 < log (normalizer t)+log (normalizer (3*t))-2*log (normalizer (2*t)) at hg
    push_cast
    linarith
  change 0 < 3*(normalizer (3*t)/(3*normalizer t))-4*(normalizer (2*t)/(2*normalizer t))^2
  apply (mul_pos_iff_of_pos_right (sq_pos_of_pos h₁)).mp
  field_simp
  rw [mul_comm t (2 : ℝ)]
  nlinarith only [hprod]

/-- Constant data at held positive sd have no finite maximizing skew.
Keeping shape fixed, a more asymmetric fit at the common join raises
the positive peak. -/
theorem constants_no_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ c : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i = c) :
    ¬ ∃ p ∈ domain σ, IsMaxOn (value x) (domain σ) p := by
  rintro ⟨p,hp,hm⟩
  let t := p.2.2.1
  let z := p.2.2.2
  let w := (|z|+1)/2
  have ht : t ∈ Ioc (0 : ℝ) 1 := hp.1.2.2.1
  have hz : z ∈ Ioo (-1 : ℝ) 1 := hp.1.2.2.2
  have hza : |z| < 1 := abs_lt.mpr ⟨by linarith [hz.1],hz.2⟩
  have hw : w ∈ Ioo (-1 : ℝ) 1 := ⟨by dsimp [w]; linarith [abs_nonneg z],
    by dsimp [w]; linarith⟩
  have hsq : z^2 < w^2 := by
    rw [← sq_abs z]
    exact pow_lt_pow_left₀ (show |z| < w by dsimp [w]; linarith) (abs_nonneg z) (by decide)
  have hdisp : dispersion t z < dispersion t w := by
    have h₀ : 0 ≤ moment 3 t+(3*moment 3 t-4*(moment 2 t)^2)*z^2 := by
      by_contra! h
      exact (dispersion_pos ht.1.le z).ne' (sqrt_eq_zero_of_nonpos h.le)
    unfold dispersion
    exact sqrt_lt_sqrt h₀ (add_lt_add_of_le_of_lt le_rfl (mul_lt_mul_of_pos_left hsq (shape_spread_pos ht.1)))
  let q : Chart := (c,sdWidth σ t w,t,w)
  have hpS : p.2.1 = sdWidth σ t z := (heldSd_width ht.1.le).mp hp.2
  have hqS : 0 < q.2.1 := sdWidth_pos hσ ht.1.le w
  have hq : q ∈ domain σ := ⟨⟨mem_univ _,hqS,ht,hw⟩,(heldSd_width (p := q) ht.1.le).mpr rfl⟩
  have hSW : q.2.1 < p.2.1 := by
    rw [hpS]
    exact div_lt_div_of_pos_left (mul_pos two_pos hσ) (dispersion_pos ht.1.le z) hdisp
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity [ht.1])
  have hpeak :
      (p.2.1*normalizer t)⁻¹ ^ n < (q.2.1*normalizer t)⁻¹ ^ n := by
    apply pow_lt_pow_left₀ _ (inv_nonneg.mpr (mul_pos hp.1.2.1 hΓ).le) hn.ne'
    exact inv_lt_inv₀ (mul_pos hp.1.2.1 hΓ) (mul_pos hqS hΓ) |>.mpr
      (mul_lt_mul_of_pos_right hSW hΓ)
  have hval : value x p ≤ (p.2.1*normalizer t)⁻¹ ^ n := by
    apply mul_le_of_le_one_right (pow_nonneg (inv_nonneg.mpr (mul_pos hp.1.2.1 hΓ).le) _)
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg fun i _ ↦
      rpow_nonneg (ratio_nonneg hp.1.2.1 hz) _))
  have hvalq : value x q = (q.2.1*normalizer t)⁻¹ ^ n := by
    have he : 1/t ≠ 0 := (one_div_pos.mpr ht.1).ne'
    simp only [q,value,likelihood,ratio,hx,sub_self,zero_div,max_self,zero_rpow he,
      Finset.sum_const_zero,neg_zero,exp_zero,mul_one]
  exact (hval.trans_lt (hpeak.trans_eq hvalq.symm)).not_ge (hm hq)

/-- Any two positive tied half or optimal uniform faces at held sd
can occur as limits of one sequence at their common height. -/
theorem tied_winning_sequences {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hx : ∀ k, x k ∈ Icc (x i) (x j)) {a b : Chart}
    (ha : a ∈ limitDomain σ \ domain σ) (hb : b ∈ limitDomain σ \ domain σ) :
    let S := 2*sqrt 3*σ
    let A := count x (x i)
    let B := count x (x j)
    let U := uniformHeight S (x j-x i) A B n
    let E := faceBound x U
    let good (q : Chart) := q.2.2.1 ≠ 0 ∨
      (x j-x i = S ∧ ((q = (x i,S,0,1) ∧ B ≤ A) ∨ (q = (x j,S,0,-1) ∧ A ≤ B)))
    good a → good b → E a = E b → 0 < E a →
      ∃ p : ℕ → Chart, (∀ j, p j ∈ domain σ) ∧ Tendsto (value x ∘ p) atTop (𝓝 (E a)) ∧
        Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
        Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b) := by
  intro S A B U E good hga hgb he hpos
  have hr {q : Chart} (hq : q ∈ limitDomain σ \ domain σ) (hg : good q) (h : 0 < E q) :
      SG4Envelope.Reaches (domain σ) (value x) q (E q) := by
    rcases hg with ht | ⟨hR,hz | hz⟩
    · exact positive_half x hσ hq ht h
    · obtain ⟨rfl,hw⟩ := hz
      have hlt : ¬ x j-x i < S := by rw [hR]; exact lt_irrefl _
      have heq : E (x i,S,0,1) = S⁻¹ ^ n*exp (-(B*exp (-eulerMascheroniConstant))) := by
        simp only [E,faceBound,ite_true,U,uniformHeight,ite_eq_right hlt,ite_eq_left hR,min_eq_right hw]
      rw [heq]
      exact (contact_faces_reach x hσ hR hx).1
    · obtain ⟨rfl,hw⟩ := hz
      have hlt : ¬ x j-x i < S := by rw [hR]; exact lt_irrefl _
      have heq : E (x j,S,0,-1) = S⁻¹ ^ n*exp (-(A*exp (-eulerMascheroniConstant))) := by
        simp only [E,faceBound,ite_true,U,uniformHeight,ite_eq_right hlt,ite_eq_left hR,min_eq_left hw]
      rw [heq]
      exact (contact_faces_reach x hσ hR hx).2
  exact SG4Envelope.tied_limits (hr ha hga hpos) (he.symm ▸ hr hb hgb (he ▸ hpos))

end
end UnivariateML.SG4HeldSd
end
