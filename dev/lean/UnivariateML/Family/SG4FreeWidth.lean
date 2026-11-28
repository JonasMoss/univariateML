module

public import UnivariateML.Family.SG4Chart
public import UnivariateML.Generic.SG4Envelope

set_option linter.style.header false

/-! # SGED with freely varying width and skew -/

@[expose] public section

open Real Set Filter
open scoped Topology

namespace UnivariateML.SG4FreeWidth

open SG4Chart

noncomputable section

def condition (μ : Option ℝ) : Set Chart :=
  {p | ∀ m, μ = some m → p ∈ heldMean m}

def domain (μ : Option ℝ) : Set Chart := finite ∩ condition μ
def limitDomain (μ : Option ℝ) : Set Chart := closedShapeSkew ∩ condition μ

def support (p : Chart) : Set ℝ :=
  Icc (p.1-p.2.1*((1-p.2.2.2)/2)) (p.1+p.2.1*((1+p.2.2.2)/2))

open Classical in
def face {n : ℕ} (x : Fin n → ℝ) (p : Chart) : ℝ :=
  if p.2.2.1 = 0 then
    if ∀ i, x i ∈ support p then p.2.1⁻¹ ^ n else 0
  else if p.2.2.2 = 1 then rightHalf x p.1 p.2.1 p.2.2.1
  else leftHalf x p.1 p.2.1 p.2.2.1

private theorem on_face {μ : Option ℝ} {c S t z : ℝ}
    (hb : (c,S,t,z) ∈ limitDomain μ \ domain μ) :
    t = 0 ∨ (0 < t ∧ (z = 1 ∨ z = -1)) := by
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1
  have ht : t ∈ Icc (0 : ℝ) 1 := hC.2.2.1
  rcases ht.1.eq_or_lt with h | h
  · exact Or.inl h.symm
  · refine Or.inr ⟨h,?_⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hC.2.2.2 with hz | hz | hz
    · exact Or.inr hz
    · exact Or.inl hz
    · exact (hb.2 ⟨⟨mem_univ _,hC.2.1,⟨h,ht.2⟩,hz⟩,hb.1.2⟩).elim

private theorem face_upper {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ} (s : ℕ → Chart)
    (b : Chart) (hb : b ∈ limitDomain μ \ domain μ) (hs : ∀ j, s j ∈ domain μ)
    (hl : Tendsto s atTop (𝓝 b)) :
    ∀ A > face x b, ∀ᶠ j in atTop, value x (s j) < A := by
  classical
  rcases b with ⟨c,S,t,z⟩
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1
  have hS : 0 < S := hC.2.1
  have hz : z ∈ Icc (-1 : ℝ) 1 := hC.2.2.2
  have hfinite (j : ℕ) : s j ∈ finite := (hs j).1
  rcases on_face hb with ht | ⟨ht,hz' | hz'⟩
  · subst t
    by_cases hx : ∀ i, x i ∈ support (c,S,0,z)
    · simpa only [face,ite_true,ite_eq_left hx] using uniform_peak_upper x hS hfinite hl
    · intro A hA
      have hA' : 0 < A := by simpa only [face,ite_true,ite_eq_right hx] using hA
      push Not at hx
      obtain ⟨i,hi⟩ := hx
      change ¬ (c-S*((1-z)/2) ≤ x i ∧ x i ≤ c+S*((1+z)/2)) at hi
      push Not at hi
      by_cases ho : x i < c-S*((1-z)/2)
      · exact (uniform_outside_left x hS hz hfinite hl i ho).eventually (gt_mem_nhds hA')
      · exact (uniform_outside_right x hS hz hfinite hl i
          (hi (le_of_not_gt ho))).eventually (gt_mem_nhds hA')
  · subst z
    simpa only [face,ite_eq_right ht.ne',ite_true] using
      rightHalf_envelope_upper x hS ht hfinite hl
  · subst z
    have hz₀ : (-1 : ℝ) ≠ 1 := by norm_num
    simpa only [face,ite_eq_right ht.ne',ite_eq_right hz₀] using
      leftHalf_envelope_upper x hS ht hfinite hl

private def eps (j : ℕ) : ℝ := ((j : ℝ)+2)⁻¹

private theorem eps_bounds (j : ℕ) : eps j ∈ Ioo (0 : ℝ) 1 := by
  have h : (1 : ℝ) < (j : ℝ)+2 := by linarith [Nat.cast_nonneg (α := ℝ) j]
  exact ⟨inv_pos.mpr (zero_lt_one.trans h),inv_lt_one_of_one_lt₀ h⟩

private theorem eps_limit : Tendsto eps atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right atTop (2 : ℝ)
    tendsto_natCast_atTop_atTop)

private theorem half_path {μ : Option ℝ} {c S t z : ℝ} (hS : 0 < S) (ht : t ∈ Ioc (0 : ℝ) 1)
    (hz : z = 1 ∨ z = -1) (hb : (c,S,t,z) ∈ condition μ) :
    let sw (j : ℕ) := S/(1-eps j)
    let sk (j : ℕ) := z*(1-eps j)
    let p (j : ℕ) : Chart := (c,sw j,t,sk j)
    (∀ j, p j ∈ domain μ) ∧ Tendsto sw atTop (𝓝 S) ∧
      Tendsto sk atTop (𝓝 z) ∧ Tendsto p atTop (𝓝 (c,S,t,z)) := by
  intro sw sk p
  have h : Tendsto (fun j ↦ 1-eps j) atTop (𝓝 1) := by
    simpa only [sub_zero] using eps_limit.const_sub 1
  have hs : Tendsto sw atTop (𝓝 S) := by
    have hh := (tendsto_const_nhds (x := S)).div h one_ne_zero
    rw [div_one] at hh
    exact hh.congr (fun _ ↦ rfl)
  have hz' : Tendsto sk atTop (𝓝 z) := by
    simpa only [mul_one] using h.const_mul z
  refine ⟨?_,hs,hz',tendsto_const_nhds.prodMk_nhds (hs.prodMk_nhds
    (tendsto_const_nhds.prodMk_nhds hz'))⟩
  intro j
  have hj := eps_bounds j
  have hp : 0 < 1-eps j := sub_pos.mpr hj.2
  have hzj : sk j ∈ Ioo (-1 : ℝ) 1 := by
    rcases hz with rfl | rfl <;> dsimp [sk] <;> constructor <;> linarith [hj.1,hj.2]
  refine ⟨⟨mem_univ _,div_pos hS hp,ht,hzj⟩,?_⟩
  intro m hm
  have hb' : c+moment 2 t*z*S = m := hb m hm
  change c+moment 2 t*(z*(1-eps j))*(S/(1-eps j)) = m
  rw [← hb']
  field_simp [hp.ne']

private theorem midpoint_held {μ : Option ℝ} {c S z : ℝ}
    (hμ : (c,S,0,z) ∈ condition μ) :
    ∀ m, μ = some m → c+S*z/2 = m := by
  intro m hm
  have h : c+moment 2 0*z*S = m := hμ m hm
  have ht : moment 2 0 = 1/2 := by norm_num [moment,normalizer,Gamma_one]
  rw [ht] at h
  linarith only [h,show (1:ℝ)/2*z*S=S*z/2 by ring]

private theorem strict_uniform_reaches {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ}
    {c S z : ℝ} (hS : 0 < S) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hμ : (c,S,0,z) ∈ condition μ)
    (hx : ∀ i, x i ∈ Ioo (c-S*((1-z)/2)) (c+S*((1+z)/2))) :
    SG4Envelope.Reaches (domain μ) (value x) (c,S,0,z) (S⁻¹ ^ n) := by
  let center (j : ℕ) := c+(1/2-moment 2 (eps j))*z*S
  let p (j : ℕ) : Chart := (center j,S,eps j,z)
  have hp (j : ℕ) : p j ∈ domain μ := by
    refine ⟨⟨mem_univ _,hS,⟨(eps_bounds j).1,(eps_bounds j).2.le⟩,hz⟩,?_⟩
    intro m hm
    change c+(1/2-moment 2 (eps j))*z*S+moment 2 (eps j)*z*S = m
    rw [← midpoint_held hμ m hm]
    ring
  have hm := (moment_cont 2 two_pos (le_refl (0 : ℝ))).tendsto.comp eps_limit
  have ht : moment 2 0 = 1/2 := by norm_num [moment,normalizer,Gamma_one]
  rw [ht] at hm
  have hc : Tendsto center atTop (𝓝 c) := by
    have hh := (((hm.const_sub (1/2)).mul_const z).mul_const S).const_add c
    norm_num at hh
    exact hh.congr (fun _ ↦ rfl)
  have hl : Tendsto p atTop (𝓝 (c,S,0,z)) :=
    hc.prodMk_nhds (tendsto_const_nhds.prodMk_nhds (eps_limit.prodMk_nhds tendsto_const_nhds))
  exact ⟨p,hp,hl,uniform_strict_trace x hS hz (.of_forall fun j ↦ (hp j).1) hl hx⟩

/-- At a supporting uniform point, every limiting skew, including a
half corner, reaches the uniform peak by width inflation and a diagonal
approach that holds the prescribed mean if present. -/
theorem uniform_reaches {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ} {c S z : ℝ}
    (hS : 0 < S) (hz : z ∈ Icc (-1 : ℝ) 1) (hμ : (c,S,0,z) ∈ condition μ)
    (hx : ∀ i, x i ∈ support (c,S,0,z)) :
    SG4Envelope.Reaches (domain μ) (value x) (c,S,0,z) (S⁻¹ ^ n) := by
  let m := c+S*z/2
  let sw (j : ℕ) := S+eps j
  let sk (j : ℕ) := (1-eps j)*z
  let cj (j : ℕ) := m-sw j*sk j/2
  let b (j : ℕ) : Chart := (cj j,sw j,0,sk j)
  have hsw (j : ℕ) : 0 < sw j := add_pos hS (eps_bounds j).1
  have hsk (j : ℕ) : sk j ∈ Ioo (-1 : ℝ) 1 := by
    have hj := eps_bounds j
    have hnonneg : 0 ≤ 1-eps j := (sub_pos.mpr hj.2).le
    have hl := mul_le_mul_of_nonneg_left hz.1 hnonneg
    have hr := mul_le_mul_of_nonneg_left hz.2 hnonneg
    constructor <;> dsimp [sk] <;> linarith [hj.1]
  have hS' : Tendsto sw atTop (𝓝 S) := by simpa only [add_zero] using eps_limit.const_add S
  have hz' : Tendsto sk atTop (𝓝 z) := by
    simpa only [sub_zero,one_mul] using (eps_limit.const_sub 1).mul_const z
  have hc' : Tendsto cj atTop (𝓝 c) := by
    have he : m-S*z/2 = c := by dsimp [m]; ring
    simpa only [he] using ((hS'.mul hz').div_const 2).const_sub m
  have hbl : Tendsto b atTop (𝓝 (c,S,0,z)) :=
    hc'.prodMk_nhds (hS'.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz'))
  refine SG4Envelope.reaches_limit hbl ((hS'.inv₀ hS.ne').pow n) ?_
  intro j
  apply strict_uniform_reaches x (hsw j) (hsk j)
  · intro a ha
    change cj j+moment 2 0*sk j*sw j = a
    have hm : m = a := midpoint_held hμ a ha
    have ht : moment 2 0 = 1/2 := by norm_num [moment,normalizer,Gamma_one]
    rw [← hm,ht]
    dsimp [cj]
    ring
  · intro i
    have hl := (hx i).1
    have hr := (hx i).2
    have hj := (eps_bounds j).1
    change c-S*((1-z)/2) ≤ x i at hl
    change x i ≤ c+S*((1+z)/2) at hr
    constructor <;> dsimp [cj,m,sw] <;> nlinarith only [hl,hr,hj]

/-- Every positively supported boundary height in the free-width chart
is reachable, including the corner where shape and skew reach their ends together. -/
theorem positive_face_reaches {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ}
    {b : Chart} (hb : b ∈ limitDomain μ \ domain μ) (hpos : 0 < face x b) :
    SG4Envelope.Reaches (domain μ) (value x) b (face x b) := by
  classical
  rcases b with ⟨c,S,t,z⟩
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1
  have hS : 0 < S := hC.2.1
  have hz : z ∈ Icc (-1 : ℝ) 1 := hC.2.2.2
  rcases on_face hb with ht | ⟨ht,hz'⟩
  · subst t
    have hx : ∀ i, x i ∈ support (c,S,0,z) := by
      by_contra h
      simp only [face,ite_true,ite_eq_right h,lt_irrefl] at hpos
    simpa only [face,ite_true,ite_eq_left hx] using uniform_reaches x hS hz hb.1.2 hx
  · have hti : t ∈ Ioc (0 : ℝ) 1 := ⟨ht,hC.2.2.1.2⟩
    obtain ⟨hp,hs,hzL,hl⟩ := half_path hS hti hz' hb.1.2
    rcases hz' with rfl | rfl
    · have hx : ∀ i, c ≤ x i := by
        by_contra h
        simp only [face,ite_eq_right ht.ne',ite_true,rightHalf,ite_eq_right h,lt_irrefl] at hpos
      have h := rightHalf_trace x hS ht hx hs tendsto_const_nhds hzL (.of_forall fun j ↦ (hp j).1)
      refine ⟨_,hp,hl,?_⟩
      simpa only [face,ite_eq_right ht.ne',ite_true,Function.comp_def] using h
    · have hz₀ : (-1 : ℝ) ≠ 1 := by norm_num
      have hx : ∀ i, -c ≤ -x i := by
        by_contra h
        simp only [face,ite_eq_right ht.ne',ite_eq_right hz₀,leftHalf,rightHalf,
          ite_eq_right h,lt_irrefl] at hpos
      have h := leftHalf_trace x hS ht (fun i ↦ neg_le_neg_iff.mp (hx i)) hs
        tendsto_const_nhds hzL (.of_forall fun j ↦ (hp j).1)
      refine ⟨_,hp,hl,?_⟩
      simpa only [face,ite_eq_right ht.ne',ite_eq_right hz₀,Function.comp_def] using h

private theorem face_lower {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ}
    (hpos : ∃ p ∈ domain μ, 0 < value x p)
    (b : Chart) (hb : b ∈ limitDomain μ \ domain μ) :
    ∀ M, (∀ y ∈ domain μ, value x y ≤ M) → face x b ≤ M := by
  intro M hM
  by_cases h : 0 < face x b
  · obtain ⟨p,hp,_,hv⟩ := positive_face_reaches x hb h
    exact le_of_tendsto hv (.of_forall fun j ↦ hM (p j) (hp j))
  · obtain ⟨y,hy,hy'⟩ := hpos
    exact (le_of_not_gt h).trans (hy'.le.trans (hM y hy))

/-- Any two boundary points with the same positive height occur as
subsequential limits along a single sequence approaching that height. -/
theorem tied_face_sequences {n : ℕ} (x : Fin n → ℝ) {μ : Option ℝ} {a b : Chart}
    (ha : a ∈ limitDomain μ \ domain μ) (hb : b ∈ limitDomain μ \ domain μ)
    (he : face x a = face x b) (hpos : 0 < face x a) :
    ∃ p : ℕ → Chart, (∀ j, p j ∈ domain μ) ∧
      Tendsto (value x ∘ p) atTop (𝓝 (face x a)) ∧
      Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b) :=
  SG4Envelope.tied_limits (positive_face_reaches x ha hpos)
    (he.symm ▸ positive_face_reaches x hb (he ▸ hpos))

private theorem positive_point {n : ℕ} (x : Fin n → ℝ) (μ : Option ℝ) :
    ∃ p ∈ domain μ, 0 < value x p := by
  let c := μ.getD 0
  refine ⟨(c,1,1,0),⟨by norm_num [finite],?_⟩,?_⟩
  · intro m h
    change c+moment 2 1*0*1 = m
    simp [c,h]
  · norm_num [value,likelihood,normalizer,exp_pos]

private theorem compare {n : ℕ} (x : Fin n → ℝ) (μ : Option ℝ)
    (hband : ∀ a > 0, ∃ K : Set Chart, IsCompact K ∧ K ⊆ closedShapeSkew ∧
      {p ∈ domain μ | a ≤ value x p} ⊆ K) :
    let D := domain μ
    let C := limitDomain μ
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F) := by
  apply SG4Envelope.compare_faces (D := domain μ) (C := limitDomain μ) (f := value x) (E := face x)
    ((continuous_value x).mono fun _ h ↦ h.1)
    (positive_point x μ) ?_ (face_upper x) (face_lower x (positive_point x μ))
  intro a ha
  obtain ⟨K,hK,hKC,hKD⟩ := hband a ha
  refine ⟨K ∩ closure (domain μ),hK.inter_right isClosed_closure,?_,
    fun p hp ↦ ⟨hKD hp,subset_closure hp.1⟩⟩
  intro b hb
  refine ⟨hKC hb.1,?_⟩
  intro m hμ
  obtain ⟨s,hs,hl⟩ := mem_closure_iff_seq_limit.mp hb.2
  exact heldMean_preserved (fun j ↦ (hs j).1) (fun j ↦ (hs j).2 m hμ) hl

private theorem some_domain {μ : ℝ} : domain (some μ) = finite ∩ heldMean μ := by
  ext p
  constructor
  · intro h
    exact ⟨h.1,h.2 _ rfl⟩
  · intro h
    refine ⟨h.1,?_⟩
    intro m hm
    have he : μ = m := Option.some.inj hm
    subst m
    exact h.2

private theorem none_domain : domain none = finite := by
  ext p
  exact ⟨fun h ↦ h.1,fun h ↦ ⟨h,fun _ h ↦ by cases h⟩⟩

/-- With mean held, zero residuals give scale collapse. Otherwise
the finite-witness test includes all supported centered uniform and
mean-constrained half envelopes, and every maximizing cluster wins. -/
theorem heldMean_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let D := domain (some μ)
    let C := limitDomain (some μ)
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    ((∀ i, x i = μ) ∧ Tendsto (fun u : ℝ ↦ f (μ,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i, x i ≠ μ) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F)) := by
  intro D C f F
  by_cases h : ∀ i, x i = μ
  · have hnm := heldMean_no_max_on_collapse hn h
    exact Or.inl ⟨h,(constant_collapse hn h).2,by simpa only [D,f,some_domain] using hnm⟩
  · push Not at h
    exact Or.inr ⟨h,compare x (some μ) (fun a ha ↦ by
      simpa only [some_domain] using heldMean_superlevel x h ha)⟩

/-- On the fitted shape domain constant data collapse. For nonconstant
data the uniform and both finite-shape half faces give the exact joint
comparison. Every convergent maximizing subsequence at nonattainment
lies on an excluded face with the supremal height. -/
theorem allFree_criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := domain none
    let C := limitDomain none
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    (∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ f (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i j, x i ≠ x j) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F)) := by
  intro D C f F
  by_cases h : ∃ i j, x i ≠ x j
  · exact Or.inr ⟨h,compare x none (fun a ha ↦ by
      simpa only [none_domain] using nonconstant_superlevel h ha)⟩
  · push Not at h
    let i : Fin n := ⟨0,hn⟩
    obtain ⟨hlim,hnm⟩ := allFree_no_max_on_collapse hn (fun j ↦ h j i)
    exact Or.inl ⟨x i,fun j ↦ h j i,hlim,by simpa only [D,f,none_domain] using hnm⟩

/-- For a nonzero centered radius, the centered uniform benchmark
over all supported widths and skews is attained at width twice that
radius. Empty support does not add any positive height. -/
theorem centered_uniform_best {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) (i : Fin n)
    (hρ : 0 < |x i-μ|) (hx : ∀ j, |x j-μ| ≤ |x i-μ|) :
    let S₀ := 2*|x i-μ|
    IsGreatest
      (face x '' {p ∈ limitDomain (some μ) | p.2.2.1 = 0}) (S₀⁻¹ ^ n) := by
  classical
  intro S₀
  have hS₀ : 0 < S₀ := mul_pos two_pos hρ
  have hμ : (μ,S₀,0,0) ∈ condition (some μ) := by
    intro m h
    have h' : μ = m := Option.some.inj h
    simpa only [heldMean,mem_ofPred_eq,mul_zero,zero_mul,add_zero] using h'
  have hC : (μ,S₀,0,0) ∈ closedShapeSkew := ⟨mem_univ _,hS₀,by norm_num,by norm_num⟩
  have hsupport (j : Fin n) : x j ∈ support (μ,S₀,0,0) := by
    have hj := abs_le.mp (hx j)
    exact ⟨by dsimp [S₀]; linarith [hj.1],by dsimp [S₀]; linarith [hj.2]⟩
  refine ⟨⟨(μ,S₀,0,0),⟨⟨hC,hμ⟩,rfl⟩,by simp only [face,ite_true,ite_eq_left hsupport]⟩,?_⟩
  rintro _ ⟨⟨c,S,t,z⟩,⟨hb,ht⟩,rfl⟩
  change t = 0 at ht
  subst t
  by_cases h : ∀ j, x j ∈ support (c,S,0,z)
  · have hm := midpoint_held hb.2 μ rfl
    have hS : 0 < S := hb.1.2.1
    have hr : |x i-μ| ≤ S/2 := by
      apply abs_le.mpr
      exact ⟨by linarith [(h i).1,hm],by linarith [(h i).2,hm]⟩
    have hs : S₀ ≤ S := by dsimp [S₀]; linarith
    simp only [face,ite_true,ite_eq_left h]
    exact pow_le_pow_left₀ (inv_pos.mpr hS).le (inv_anti₀ hS₀ hs) _
  · simp only [face,ite_true,ite_eq_right h]
    exact pow_nonneg (inv_pos.mpr hS₀).le _

/-- The best all-free uniform likelihood is the peak at the sample
range, counting a sample tied at either extreme as supported. -/
theorem range_uniform_best {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hR : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    let R := x j-x i
    IsGreatest (face x '' {p ∈ limitDomain none | p.2.2.1 = 0}) (R⁻¹ ^ n) := by
  classical
  intro R
  let c := (x i+x j)/2
  have hR₀ : 0 < R := sub_pos.mpr hR
  have hC : (c,R,0,0) ∈ closedShapeSkew := ⟨mem_univ _,hR₀,by norm_num,by norm_num⟩
  have hcond : (c,R,0,0) ∈ condition none := fun _ h ↦ by cases h
  have hsupport (k : Fin n) : x k ∈ support (c,R,0,0) := by
    rcases hx k with ⟨hl,hh⟩
    exact ⟨by dsimp [c,R]; linarith,by dsimp [c,R]; linarith⟩
  refine ⟨⟨(c,R,0,0),⟨⟨hC,hcond⟩,rfl⟩,by simp only [face,ite_true,ite_eq_left hsupport]⟩,?_⟩
  rintro _ ⟨⟨a,S,t,z⟩,⟨hb,ht⟩,rfl⟩
  change t = 0 at ht
  subst t
  by_cases h : ∀ k, x k ∈ support (a,S,0,z)
  · have hS : 0 < S := hb.1.2.1
    have hs : R ≤ S := by dsimp [R]; linarith [(h i).1,(h j).2]
    simp only [face,ite_true,ite_eq_left h]
    exact pow_le_pow_left₀ (inv_pos.mpr hS).le (inv_anti₀ hR₀ hs) _
  · simp only [face,ite_true,ite_eq_right h]
    exact pow_nonneg (inv_pos.mpr hR₀).le _

/-- A feasible witness beating the range-uniform value and certified
upper bounds for both optimized half profiles forces a finite maximum. -/
theorem strict_witness_suffices {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hR : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j))
    {p : Chart} (hp : p ∈ finite) {L R : ℝ}
    (hL : ∀ t ∈ Ioc (0 : ℝ) 1, ∀ S > 0, leftHalf x (x j) S t ≤ L)
    (hR' : ∀ t ∈ Ioc (0 : ℝ) 1, ∀ S > 0, rightHalf x (x i) S t ≤ R)
    (h : max ((x j-x i)⁻¹ ^ n) (max L R) < value x p) :
    ∃ q ∈ finite, IsMaxOn (value x) finite q := by
  let D := domain none
  let C := limitDomain none
  let f := value x
  let F := sSup (SG4Envelope.faceHeights D C (face x))
  have hx' : ∃ k l, x k ≠ x l := ⟨i,j,hR.ne⟩
  obtain ⟨hF,hcmp,_⟩ := compare x none (fun a ha ↦ by
    simpa only [none_domain] using nonconstant_superlevel hx' ha)
  have hF' : F ≤ f p := by
    apply hF.2
    intro y hy
    rcases mem_insert_iff.mp hy with rfl | ⟨q,hq,rfl⟩
    · exact (pow_nonneg (inv_nonneg.mpr (sub_nonneg.mpr hR.le)) _).trans
        ((le_max_left _ _).trans h.le)
    · rcases q with ⟨c,S,t,z⟩
      have hC := hq.1.1
      have hS : 0 < S := hC.2.1
      rcases on_face hq with ht | ⟨ht,hz | hz⟩
      · exact (range_uniform_best x i j hR hx).2
          (mem_image_of_mem (face x) ⟨hq.1,ht⟩) |>.trans ((le_max_left _ _).trans h.le)
      · subst z
        have hu := (rightHalf_join_best x i hS ht (fun k ↦ (hx k).1) c).1
        have hv := hR' t ⟨ht,hC.2.2.1.2⟩ S hS
        have h' : rightHalf x c S t ≤ f p :=
          hu.trans (hv.trans ((le_max_right L R).trans ((le_max_right _ _).trans h.le)))
        simpa only [face,ite_eq_right ht.ne',ite_true] using h'
      · subst z
        have hu := (leftHalf_join_best x j hS ht (fun k ↦ (hx k).2) c).1
        have hv := hL t ⟨ht,hC.2.2.1.2⟩ S hS
        have h' : leftHalf x c S t ≤ f p :=
          hu.trans (hv.trans ((le_max_left L R).trans ((le_max_right _ _).trans h.le)))
        have hneg : (-1 : ℝ) ≠ 1 := by norm_num
        simpa only [face,ite_eq_right ht.ne',ite_eq_right hneg] using h'
  simpa only [none_domain] using hcmp.mpr ⟨p,none_domain.symm ▸ hp,hF'⟩

end
end UnivariateML.SG4FreeWidth
end
