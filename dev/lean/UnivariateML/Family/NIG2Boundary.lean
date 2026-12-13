module

public import UnivariateML.Family.NIG2Criterion
public import UnivariateML.Generic.NIG2HalfProfile
public import UnivariateML.Family.NIGNormalFace

import Mathlib.Tactic

set_option linter.style.header false

/-! Reachability and the explicit likelihood envelope of the all-free NIG boundary. -/

@[expose] public section

namespace UnivariateML.NIG2Boundary

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIG2Escape UnivariateML.NIG2Criterion UnivariateML.NIG2SequentialCompactness
open UnivariateML.NIGCollapse UnivariateML.NIGExponent

noncomputable section

/-- Boundary likelihood candidates. The bounded-shape constructor includes
Cauchy and skew-Cauchy. The inverse Gaussian constructor includes Lévy.
Contacts are represented by their reachable upper envelopes. -/
inductive FaceValue {n : ℕ} (x : Fin n → ℝ) : ℝ → Prop
  | zero : FaceValue x 0
  | normal (κ c : ℝ) (hκ : 0 < κ) :
      FaceValue x (∏ i, √(κ/(2*π))*exp (-(κ*(x i-c)^2/2)))
  | boundedShape (a b d z : ℝ) (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d) :
      FaceValue x (likelihood x a b d z)
  | inverseGaussian (s h t z : ℝ) (hs : s = 1 ∨ s = -1) (hh : 0 < h) (ht : 0 ≤ t) :
      FaceValue x (∏ i, NIGFaces.igDensity h t (s*(x i-z)))
  | halfMass (z a b : ℝ) (hm : n = 2*NIGCollapse.multiplicity x z)
      (ha : 0 ≤ a) (hb : |b| ≤ a) : FaceValue x (halfValue x z a b)
  | thirdMass (z : ℝ) (he : extreme x z) (hm : n = 3*NIGCollapse.multiplicity x z) :
      FaceValue x (thirdValue x z)

private def scale (k : ℕ) : ℝ := (k : ℝ)+1

private theorem scale_pos (k : ℕ) : 0 < scale k := by unfold scale; positivity

private theorem scale_tendsto : Tendsto scale atTop atTop :=
  tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop

private def small (k : ℕ) : ℝ := (scale k)⁻¹

private theorem small_pos (k : ℕ) : 0 < small k := inv_pos.mpr (scale_pos k)

private theorem small_le_one (k : ℕ) : small k ≤ 1 := by
  unfold small
  exact inv_le_one_of_one_le₀ (by unfold scale; linarith only [Nat.cast_nonneg (α := ℝ) k])

private theorem small_tendsto : Tendsto small atTop (𝓝 0) := tendsto_inv_atTop_zero.comp scale_tendsto

private theorem escapes_of_exterior_limit {u : ℕ → Param} {p : Param}
    (hp : p ∉ feasible) (h : Tendsto u atTop (𝓝 p)) : escaping u := by
  rintro ⟨p',hp',φ,hφ,ht⟩
  have he := tendsto_nhds_unique ht (h.comp hφ.tendsto_atTop)
  exact hp (he ▸ hp')

private theorem escapes_of_coordinate_atTop {u : ℕ → Param} {g : Param → ℝ}
    (hg : Continuous g) (h : Tendsto (g ∘ u) atTop atTop) : escaping u := by
  rintro ⟨p,hp,φ,hφ,ht⟩
  have hreal := hg.continuousAt.tendsto.comp ht
  have hlarge := (h.comp hφ.tendsto_atTop).eventually (eventually_ge_atTop (g p+1))
  linarith only [ge_of_tendsto hreal hlarge]

private theorem reaches {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param} {L : ℝ}
    (hu : ∀ᶠ k in atTop, u k ∈ feasible) (hex : escaping u)
    (hL : Tendsto (joint x ∘ u) atTop (𝓝 L)) :
    L ∈ boundaryValues (joint x) feasible :=
  mem_insert_of_mem _ ⟨u,hu,hex,hL⟩

private theorem normal_reachable {n : ℕ} (x : Fin n → ℝ) {κ : ℝ} (hκ : 0 < κ) (c : ℝ) :
    (∏ i, √(κ/(2*π))*exp (-(κ*(x i-c)^2/2))) ∈ boundaryValues (joint x) feasible := by
  let u k : Param := (κ*scale k,0,scale k,c)
  let Q k := q (scale k) c
  have hp (k : ℕ) : u k ∈ feasible := by
    have h := scale_pos k
    exact ⟨h,by change |(0:ℝ)| < κ*scale k; rw [abs_zero]; positivity⟩
  have hQ : Tendsto Q atTop atTop := by
    apply tendsto_atTop_mono _ scale_tendsto
    intro k
    change scale k ≤ √(scale k^2+c^2)
    rw [le_sqrt (scale_pos k).le (by positivity)]
    linarith only [sq_nonneg c]
  have hQrat : Tendsto (fun k ↦ Q k/scale k) atTop (𝓝 1) := by
    have h := (((small_tendsto.const_mul c).pow 2).const_add 1).sqrt
    simp only [mul_zero,zero_pow (by decide : 2 ≠ 0),add_zero,sqrt_one] at h
    refine h.congr fun k ↦ ?_
    have hs := scale_pos k
    change √(1+(c*(scale k)⁻¹)^2) = Q k/scale k
    calc
      _ = √((scale k^2+c^2)/scale k^2) := by
        congr 1
        field_simp [hs.ne']
      _ = _ := by
        rw [sqrt_div (by positivity), sqrt_sq hs.le]
        rfl
  have hlimκ : Tendsto (fun k ↦ κ*scale k*scale k^2/(Q k)^3) atTop (𝓝 κ) := by
    have h := (tendsto_const_nhds (x := κ)).div (hQrat.pow 3) (by norm_num : (1:ℝ)^3 ≠ 0)
    simp only [one_pow,div_one] at h
    refine h.congr fun k ↦ ?_
    change κ/(Q k/scale k)^3 = _
    rw [div_pow, div_div_eq_mul_div]
    ring
  have hd (y : ℝ) :=
    NIGNormalFace.normal_escaping_radius_face (β := fun _ ↦ 0) (c := fun _ ↦ c) hκ y hQ hlimκ
      tendsto_const_nhds (Eventually.of_forall fun k ↦
        ⟨(hp k).1,(hp k).2,by simp⟩)
  exact reaches x (Eventually.of_forall hp) (escapes_of_coordinate_atTop
    (continuous_fst.comp (continuous_snd.comp continuous_snd)) scale_tendsto)
    (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hd (x i))

private theorem bounded_shape_reachable {n : ℕ} (x : Fin n → ℝ)
    {a b d z : ℝ} (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d) :
    likelihood x a b d z ∈ boundaryValues (joint x) feasible := by
  let u k : Param := (a+small k,b,d,z)
  have hα := small_tendsto.const_add a
  rw [add_zero] at hα
  have hp (k : ℕ) : u k ∈ feasible := by
    refine ⟨hd,?_⟩
    change |b| < a+small k
    rw [hb]
    exact lt_add_of_pos_right _ (small_pos k)
  have ht (i : Fin n) :=
    NIGFaces.bounded_shape_face ha hd hα (tendsto_const_nhds (x := b))
      (tendsto_const_nhds (x := d)) (tendsto_const_nhds (x := x i-z))
      (Eventually.of_forall fun k ↦ (abs_nonneg _).trans (hp k).2.le)
  have hU : Tendsto u atTop (𝓝 (a,b,d,z)) := hα.prodMk_nhds tendsto_const_nhds
  have he : (a,b,d,z) ∉ feasible := by
    intro h
    exact (lt_irrefl a) (hb ▸ h.2)
  exact reaches x (Eventually.of_forall hp) (escapes_of_exterior_limit he hU)
    (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ ht i)

private theorem inverse_gaussian_reachable {n : ℕ} (x : Fin n → ℝ)
    {s h T z : ℝ} (hs : s = 1 ∨ s = -1) (hh : 0 < h) (hT : 0 ≤ T) :
    (∏ i, NIGFaces.igDensity h T (s*(x i-z))) ∈ boundaryValues (joint x) feasible := by
  let α k := T+1+scale k
  let t k := T+small k
  let δ k := √(h/α k)
  let u k : Param := (α k,s*(α k-t k),δ k,z)
  have ha (k : ℕ) : 0 < α k := by dsimp [α]; have := scale_pos k; positivity
  have hα : Tendsto α atTop atTop := tendsto_atTop_add_const_left _ _ scale_tendsto
  have ht : Tendsto t atTop (𝓝 T) := by simpa only [add_zero] using small_tendsto.const_add T
  have hδ : Tendsto δ atTop (𝓝 0) := by
    have h := ((tendsto_inv_atTop_zero.comp hα).const_mul h).sqrt
    simpa only [δ,mul_zero,sqrt_zero,Function.comp_apply,div_eq_mul_inv] using h
  have hshape : Tendsto (fun k ↦ α k*(δ k)^2) atTop (𝓝 h) := by
    refine tendsto_const_nhds.congr fun k ↦ ?_
    dsimp [δ]
    rw [sq_sqrt (by positivity [ha k])]
    field_simp [(ha k).ne']
  have hc (k : ℕ) : 0 < δ k ∧ |α k-t k| < α k := by
    have htp : 0 < t k := by dsimp [t]; have := small_pos k; positivity
    have hta : t k ≤ α k := by
      dsimp [t,α]
      linarith only [small_le_one k,scale_pos k]
    exact ⟨by dsimp [δ]; positivity [ha k],by rw [abs_of_nonneg (sub_nonneg.mpr hta)]; linarith⟩
  have hp (k : ℕ) : u k ∈ feasible := by
    change 0 < δ k ∧ |s*(α k-t k)| < α k
    rcases hs with rfl | rfl <;> simpa only [one_mul,neg_one_mul,abs_neg] using hc k
  have hd (y : ℝ) :
      Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y-(u k).2.2.2)) atTop
        (𝓝 (NIGFaces.igDensity h T (s*(y-z)))) := by
    have hlim := NIGFaces.regular_ig_face hh hα hδ ht hshape
      (tendsto_const_nhds (x := s*(y-z))) (Eventually.of_forall hc)
    refine hlim.congr fun k ↦ ?_
    rcases hs with rfl | rfl
    · simp [u]
    · simpa [u] using (density_reflect (α k) (α k-t k) (δ k) (-(y-z))).symm
  exact reaches x (Eventually.of_forall hp) (escapes_of_coordinate_atTop continuous_fst hα)
    (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hd (x i))

private theorem half_reachable {n : ℕ} (x : Fin n → ℝ)
    {z a b : ℝ} (hm : n = 2*NIGCollapse.multiplicity x z) (ha : 0 ≤ a) (hb : |b| ≤ a) :
    halfValue x z a b ∈ boundaryValues (joint x) feasible := by
  let u k : Param := (a+small k,b,small k,z)
  have hα := small_tendsto.const_add a
  rw [add_zero] at hα
  have hp (k : ℕ) : u k ∈ feasible :=
    ⟨small_pos k,hb.trans_lt (lt_add_of_pos_right _ (small_pos k))⟩
  have hU : Tendsto u atTop (𝓝 (a,b,0,z)) :=
    hα.prodMk_nhds (tendsto_const_nhds.prodMk_nhds (small_tendsto.prodMk_nhds tendsto_const_nhds))
  have he : (a,b,0,z) ∉ feasible := fun hh ↦ (lt_irrefl (0:ℝ)) hh.1
  have ht := half_contact_likelihood x hm ha hα tendsto_const_nhds small_tendsto
    (tendsto_const_nhds (x := z)) (Eventually.of_forall hp)
  have ht' : Tendsto (joint x ∘ u) atTop (𝓝 (halfValue x z a b)) := by
    refine ht.congr fun k ↦ ?_
    simp [joint, u]
  exact reaches x (Eventually.of_forall hp) (escapes_of_exterior_limit he hU) ht'

private theorem third_reachable {n : ℕ} (x : Fin n → ℝ)
    {z : ℝ} (he : extreme x z) (hm : n = 3*NIGCollapse.multiplicity x z) :
    thirdValue x z ∈ boundaryValues (joint x) feasible := by
  classical
  obtain ⟨s,hs,hside⟩ : ∃ s : ℝ, (s = 1 ∨ s = -1) ∧ ∀ i, s*z ≤ s*x i := by
    rcases he with he | he
    · exact ⟨1,Or.inl rfl,fun i ↦ by simpa using he i⟩
    · exact ⟨-1,Or.inr rfl,fun i ↦ by simpa using he i⟩
  let y i := s*x i
  let z' := s*z
  let r k := scale k
  let α k := r k^3
  let β k := r k^3-(r k)⁻¹
  let δ k := (r k)⁻¹^2
  let μ k := z'-(r k)⁻¹/3
  let u k : Param := (α k,s*β k,δ k,s*μ k)
  have hy (i : Fin n) : y i = z' ↔ x i = z := by
    rcases hs with rfl | rfl <;> simp [y,z']
  have hm' : NIGCollapse.multiplicity y z' = NIGCollapse.multiplicity x z := by
    unfold NIGCollapse.multiplicity
    congr 1
    exact filter_congr fun i _ ↦ hy i
  obtain ⟨hp,ht⟩ := sharp_third_contact_path y hside (hm'.symm ▸ hm)
  have hp' : ∀ᶠ k in atTop, u k ∈ feasible := by
    filter_upwards [scale_tendsto.eventually hp] with k hk
    change 0 < δ k ∧ |s*β k| < α k
    rcases hs with rfl | rfl <;> simpa only [α,β,δ,r,one_mul,neg_one_mul,abs_neg] using hk
  have hv : (√(27*exp (-3)/(2*π)))^(NIGCollapse.multiplicity y z')*
      ∏ i ∈ univ.filter (fun i ↦ y i ≠ z'), thirdRemote 0 (y i-z') = thirdValue x z := by
    unfold thirdValue
    rw [hm',show (univ.filter (fun i ↦ y i ≠ z')) = univ.filter (fun i ↦ x i ≠ z) from
      filter_congr fun i _ ↦ not_congr (hy i)]
    congr 1
    apply prod_congr rfl
    intro i _
    have hb : |y i-z'| = |x i-z| := by
      change |s*x i-s*z| = _
      rw [← mul_sub]
      rcases hs with rfl | rfl <;> simp only [one_mul,neg_one_mul,abs_neg]
    rw [← hb, abs_of_nonneg (sub_nonneg.mpr (hside i))]
  rw [hv] at ht
  have ht' : Tendsto (joint x ∘ u) atTop (𝓝 (thirdValue x z)) := by
    refine (ht.comp scale_tendsto).congr fun k ↦ ?_
    unfold joint likelihood
    apply prod_congr rfl
    intro i _
    change density (α k) (β k) (δ k) (s*x i-μ k) =
      density (α k) (s*β k) (δ k) (x i-s*μ k)
    rcases hs with rfl | rfl
    · simp
    · rw [neg_one_mul, neg_one_mul, neg_one_mul, ← density_reflect (α k) (β k) (δ k) (-x i-μ k)]
      congr 1
      ring
  exact reaches x hp' (escapes_of_coordinate_atTop continuous_fst
    (scale_tendsto.atTop_pow₀ (by decide : 3 ≠ 0))) ht'

/-- The normal, closed-cone regular, side and contact envelope values
listed by the escape theorem are reachable by admissible sequences. -/
theorem face_reachable {n : ℕ} (x : Fin n → ℝ) {v : ℝ} (hv : FaceValue x v) :
    v ∈ boundaryValues (joint x) feasible := by
  cases hv with
  | zero => exact mem_insert _ _
  | normal κ c hk => exact normal_reachable x hk c
  | boundedShape a b d z ha hb hd => exact bounded_shape_reachable x ha hb hd
  | inverseGaussian s h t z hs hh ht => exact inverse_gaussian_reachable x hs hh ht
  | halfMass z a b hm ha hb => exact half_reachable x hm ha hb
  | thirdMass z he hm => exact third_reachable x he hm

private theorem trace_le_face {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param} {v : ℝ}
    (hv : Trace x u v) : ∃ f, FaceValue x f ∧ v ≤ f := by
  cases hv with
  | normal κ c hk _ h => exact ⟨_,.normal κ c hk,h.le⟩
  | boundedShape a b d z ha hb hd _ _ _ _ _ h => exact ⟨_,.boundedShape a b d z ha hb hd,h.le⟩
  | inverseGaussian s h t z hs hh ht _ _ _ _ he => exact ⟨_,.inverseGaussian s h t z hs hh ht,he.le⟩
  | halfMass z a b v hm ha hb _ _ _ _ _ _ h => exact ⟨_,.halfMass z a b hm ha hb,h⟩
  | thirdMass z s T hs hside hm _ _ _ _ _ _ _ h =>
    have he : extreme x z := by
      rcases hs with rfl | rfl
      · exact Or.inl fun i ↦ sub_nonneg.mp (by simpa using hside i)
      · exact Or.inr fun i ↦ sub_nonpos.mp (by simpa using hside i)
    exact ⟨_,.thirdMass z he hm,h⟩

/-- The best reachable boundary value is the supremum of the explicit
normal, Cauchy, skew-Cauchy, inverse Gaussian, Lévy and critical contact values. -/
theorem bestBoundary_eq_face_sup {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) (hm : massSafe x) :
    bestBoundary x = sSup {v | FaceValue x v} := by
  let B := boundaryValues (joint x) feasible
  let F := {v | FaceValue x v}
  have hB : BddAbove B := boundary_bddAbove ((bounded_iff_massSafe x hij).2 hm)
  have hsub : F ⊆ B := fun _ hv ↦ face_reachable x hv
  have hF : BddAbove F := hB.mono hsub
  have hF₀ : 0 ≤ sSup F := le_csSup hF FaceValue.zero
  refine le_antisymm ?_ (csSup_le_csSup hB ⟨0,FaceValue.zero⟩ hsub)
  apply csSup_le ⟨0,mem_insert _ _⟩
  intro v hv
  rcases mem_insert_iff.mp hv with rfl | hv
  · exact hF₀
  · by_cases hnon : v ≤ 0
    · exact hnon.trans hF₀
    · have hvpos : 0 < v := lt_of_not_ge hnon
      obtain ⟨u,hu,hx,hv⟩ := hv
      have hp : ∀ᶠ k in atTop, v/2 ≤ joint x (u k) :=
        (hv.eventually (eventually_gt_nhds (half_lt_self hvpos))).mono fun _ hk ↦ hk.le
      obtain ⟨φ,hφ,L,_,hLt,htrace⟩ :=
        competitive_escape_subsequence x hij hm (half_pos hvpos) hu hp hx
      have he : L = v := tendsto_nhds_unique hLt (hv.comp hφ.tendsto_atTop)
      obtain ⟨r,hr,hU⟩ := trace_le_face x htrace
      exact (he ▸ hU).trans (le_csSup hF hr)

/-- The attainment criterion expressed directly in terms of the explicit
boundary envelopes. -/
theorem attainment_iff_face_sup {n : ℕ} (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) :
    (∃ p ∈ feasible, IsMaxOn (joint x) feasible p) ↔
      massSafe x ∧ ∃ p ∈ feasible, sSup {v | FaceValue x v} ≤ joint x p := by
  rw [attainment_iff x hij]
  constructor
  · rintro ⟨hm,p,hp,hL⟩
    exact ⟨hm,p,hp,(bestBoundary_eq_face_sup x hij hm) ▸ hL⟩
  · rintro ⟨hm,p,hp,hL⟩
    exact ⟨hm,p,hp,(bestBoundary_eq_face_sup x hij hm).symm ▸ hL⟩


/-- The all-free interior half-mass coefficient attains its envelope at
the Cauchy endpoint when the signed sum vanishes, or at the unique positive
score root and its maximizing tilt otherwise. -/
theorem half_envelope_max {n : ℕ} (x : Fin n → ℝ) (z : ℝ)
    (hleft : ∃ i, x i < z) (hright : ∃ i, z < x i) :
    let J := univ.filter (fun i ↦ x i ≠ z)
    let y i := x i-z
    let S := ∑ i ∈ J, y i
    let d i := |y i|
    ∃ a ≥ 0,
      (if S = 0 then a = 0 else 0 < a ∧
        NIG2HalfProfile.score J d |S| a = 0 ∧
          ∀ b > 0, NIG2HalfProfile.score J d |S| b = 0 → b = a) ∧
      ∀ A B : ℝ, 0 ≤ A → |B| ≤ A →
        halfValue x z A B ≤ halfValue x z a (if 0 ≤ S then a else -a) := by
  classical
  dsimp only
  let J := univ.filter (fun i ↦ x i ≠ z)
  let y i := x i-z
  let S := ∑ i ∈ J, y i
  let d i := |y i|
  let tilt (a : ℝ) := if 0 ≤ S then a else -a
  let f := NIG2HalfProfile.logProfile J d |S|
  let C := (1/π)^(NIGCollapse.multiplicity x z)*∏ i ∈ J, 1/(π*(d i)^2)
  have hl : ∃ i ∈ J, y i < 0 := by
    obtain ⟨i,hi⟩ := hleft
    exact ⟨i,mem_filter.mpr ⟨mem_univ _,hi.ne⟩,sub_neg.mpr hi⟩
  have hr : ∃ i ∈ J, 0 < y i := by
    obtain ⟨i,hi⟩ := hright
    exact ⟨i,mem_filter.mpr ⟨mem_univ _,hi.ne'⟩,sub_pos.mpr hi⟩
  have hJ : J.Nonempty := by obtain ⟨i,hi,_⟩ := hl; exact ⟨i,hi⟩
  have hd (i : Fin n) (hi : i ∈ J) : 0 < d i := abs_pos.mpr (sub_ne_zero.mpr (mem_filter.mp hi).2)
  have hgap : |S| < ∑ i ∈ J, d i := NIG2HalfProfile.signed_sum_lt_distance_sum y hl hr
  have hC : 0 ≤ C := by
    unfold C
    exact mul_nonneg (by positivity) (prod_nonneg fun i hi ↦ by
      have hp := hd i hi
      positivity)
  have hprof (a : ℝ) (ha : 0 ≤ a) : halfValue x z a (tilt a) = C*exp (f a) := by
    have h := NIG2HalfProfile.remote_product_eq_profile J y ha
    change (∏ i ∈ J, remoteHalf a (tilt a) (y i)) =
      (∏ i ∈ J, 1/(π*(d i)^2))*exp (f a) at h
    unfold halfValue C
    rw [h]
    ring
  have ht (a : ℝ) (ha : 0 ≤ a) :
      (∀ A ≥ 0, f A ≤ f a) → ∀ A B : ℝ, 0 ≤ A → |B| ≤ A →
        halfValue x z A B ≤ halfValue x z a (tilt a) := by
    intro hm A B hA hB
    have htilt := (NIG2Contact.half_remote_best_tilt x z hA hB).2
    have hle : halfValue x z A B ≤ halfValue x z A (tilt A) :=
      mul_le_mul_of_nonneg_left htilt (by positivity)
    rw [hprof A hA] at hle
    rw [hprof a ha]
    exact hle.trans (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (hm A hA)) hC)
  by_cases hS : S = 0
  · refine ⟨0,le_rfl,?_,ht 0 le_rfl ?_⟩
    · change if S = 0 then (0:ℝ) = 0 else _
      simp only [ite_eq_left hS]
    intro A hA
    rcases eq_or_lt_of_le hA with h | h
    · rw [← h]
    · dsimp [f]
      rw [hS,abs_zero]
      exact (NIG2HalfProfile.endpoint_is_strict_max hJ d hd h).le
  · obtain ⟨a,ha,hr,hu,hmax⟩ :=
      NIG2HalfProfile.root_is_strict_max hJ d hd (abs_pos.mpr hS) hgap
    refine ⟨a,ha.le,?_,ht a ha.le ?_⟩
    · change if S = 0 then a = 0 else _
      rw [ite_eq_right hS]
      exact ⟨ha,hr,hu⟩
    intro A hA
    by_cases h : A = a
    · rw [h]
    · exact (hmax A hA h).le

end
end UnivariateML.NIG2Boundary
end
