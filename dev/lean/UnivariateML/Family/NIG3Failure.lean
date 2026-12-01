module

public import UnivariateML.Family.NIG3Criterion

import Mathlib.Tactic

set_option linter.style.header false

/-! Competitive escaping subsequences with their regular chart limits and
exact oriented third-contact products. The branch selection refines the
second-pass proof because its internal chart witnesses are private. -/

@[expose] public section

namespace UnivariateML.NIG3Failure

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIGExponent UnivariateML.NIGCollapse UnivariateML.NIG2Escape
open UnivariateML.NIG2Regular UnivariateML.NIG2Criterion UnivariateML.NIG2Boundary
open UnivariateML.NIG2SequentialCompactness UnivariateML.NIG3Criterion

noncomputable section

/-- The location at which the marginal exponent is minimized. -/
def normalCenter (β δ μ γ : ℝ) : ℝ := μ+δ*β/γ

private theorem center_relation {α β δ μ : ℝ} (hd : 0 < δ) (hb : |β| < α) :
    let c := normalCenter β δ μ (√(α^2-β^2))
    β = α*(c-μ)/q δ (c-μ) := by
  let γ := √(α^2-β^2)
  let c := normalCenter β δ μ γ
  have ha := (abs_nonneg _).trans_lt hb
  have hg₂ : 0 < α^2-β^2 := by
    have h := pow_lt_pow_left₀ hb (abs_nonneg β) (by decide : 2 ≠ 0)
    simpa only [sq_abs,sub_pos] using h
  have hg : 0 < γ := sqrt_pos.2 hg₂
  have hg' : γ^2 = α^2-β^2 := sq_sqrt hg₂.le
  have hc : c-μ = δ*β/γ := by dsimp [c,normalCenter]; ring
  have hV : q δ (c-μ) = δ*α/γ := by
    unfold q
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos (mul_pos hd ha) hg)).2
    rw [hc]
    field_simp [hg.ne']
    linarith only [hg']
  change β = α*(c-μ)/q δ (c-μ)
  rw [hV,hc]
  field_simp [hd.ne',ha.ne',hg.ne']

/-- Exact likelihood limit on either of the selected third-contact charts. -/
def ThirdProduct {n : ℕ} (x : Fin n → ℝ) (u : ℕ → Param) (z s T L : ℝ) : Prop :=
  let R := ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (s*(x i-z))
  (∃ a > 0, ∃ v : ℝ,
    Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop (𝓝 a) ∧
    Tendsto (fun k ↦ s*(z-(u k).2.2.2)/(u k).2.2.1) atTop (𝓝 v) ∧
    L = (NIGContactPeak.finitePeak a v)^(multiplicity x z)*R) ∨
  (Tendsto (fun k ↦ (u k).1*(u k).2.2.1) atTop atTop ∧ ∃ w > 0,
    Tendsto (fun k ↦ s*(z-(u k).2.2.2)/((u k).1*(u k).2.2.1^2)) atTop (𝓝 w) ∧
    L = (√(1/(2*π*w^3))*exp (-(1/(2*w))))^(multiplicity x z)*R)

/-- The finite competitive traces in the mass-safe regime. The
positive-scale boundary uses a single closed-cone formula:
zero shape gives Cauchy and nonzero shape with boundary tilt gives
skew-Cauchy. A zero rate in the side trace gives Lévy. -/
inductive DetailedTrace {n : ℕ} (x : Fin n → ℝ) (u : ℕ → Param) (L : ℝ) : Prop
  | normal (κ c : ℝ) (hκ : 0 < κ)
      (hQ : Tendsto (fun k ↦ q (u k).2.2.1 (u k).2.2.2) atTop atTop)
      (hK : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2/(q (u k).2.2.1 (u k).2.2.2)^3)
        atTop (𝓝 κ))
      (hc : Tendsto (fun k ↦ normalCenter (u k).2.1 (u k).2.2.1 (u k).2.2.2
        (√((u k).1^2-(u k).2.1^2))) atTop (𝓝 c))
      (hd : ∀ y : ℝ, Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y-(u k).2.2.2))
        atTop (𝓝 (√(κ/(2*π))*exp (-(κ*(y-c)^2/2)))))
      (hL : L = ∏ i, √(κ/(2*π))*exp (-(κ*(x i-c)^2/2)))
  | boundedShape (a b d z : ℝ) (ha : 0 ≤ a) (hb : |b| = a) (hd : 0 < d)
      (hα : Tendsto (fun k ↦ (u k).1) atTop (𝓝 a))
      (hβ : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b))
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 d))
      (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
      (hpoint : ∀ y : ℝ, Tendsto (fun k ↦
        density (u k).1 (u k).2.1 (u k).2.2.1 (y-(u k).2.2.2)) atTop (𝓝 (density a b d (y-z))))
      (hL : L = likelihood x a b d z)
  | inverseGaussian (s h t z : ℝ) (hs : s = 1 ∨ s = -1) (hh : 0 < h) (ht : 0 ≤ t)
      (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
      (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
      (hH : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 h))
      (hT : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 t))
      (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
      (hd : ∀ y : ℝ, Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y-(u k).2.2.2))
        atTop (𝓝 (NIGFaces.igDensity h t (s*(y-z)))))
      (hL : L = ∏ i, NIGFaces.igDensity h t (s*(x i-z)))
  | halfMass (z a b v : ℝ) (hm : n = 2*NIGCollapse.multiplicity x z)
      (ha : 0 ≤ a) (hb : |b| ≤ a)
      (hα : Tendsto (fun k ↦ (u k).1) atTop (𝓝 a))
      (hβ : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b))
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
      (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
      (hv : Tendsto (fun k ↦ (z-(u k).2.2.2)/(u k).2.2.1) atTop (𝓝 v))
      (hL : L = halfValue x z a b/(1+v^2)^(NIGCollapse.multiplicity x z))
      (hU : L ≤ halfValue x z a b)
  | thirdMass (z s T : ℝ) (hs : s = 1 ∨ s = -1) (hside : ∀ i, 0 ≤ s*(x i-z))
      (hm : n = 3*NIGCollapse.multiplicity x z)
      (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
      (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
      (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
      (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 0))
      (hT : 0 ≤ T)
      (ht : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 T))
      (hr : thirdRegime z s u)
      (hL : L ≤ thirdValue x z)
      (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
      (hexact : ThirdProduct x u z s T L)

private theorem normal_parameter_subsequence {n : ℕ}
    (x : Fin n → ℝ) {i j : Fin n} (hij : x i < x j) {α β δ μ : ℕ → ℝ} {ε : ℝ}
    (he : 0 < ε)
    (hQ : Tendsto (fun k ↦ q (δ k) (μ k)) atTop atTop)
    (hp : ∀ᶠ k in atTop, 0 < δ k ∧ |β k| < α k)
    (hL : ∀ᶠ k in atTop, ε ≤ likelihood x (α k) (β k) (δ k) (μ k)) :
    ∃ κ > 0, ∃ c : ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (fun k ↦ α (φ k)*(δ (φ k))^2/(q (δ (φ k)) (μ (φ k)))^3) atTop (𝓝 κ) ∧
      Tendsto (fun k ↦ normalCenter (β (φ k)) (δ (φ k)) (μ (φ k))
        (√((α (φ k))^2-(β (φ k))^2))) atTop (𝓝 c) ∧
      ∀ u : ℝ, Tendsto (fun k ↦ density (α (φ k)) (β (φ k)) (δ (φ k)) (u-μ (φ k)))
        atTop (𝓝 (√(κ/(2*π))*exp (-(κ*(u-c)^2/2)))) := by
  let K k := α k*(δ k)^2/(q (δ k) (μ k))^3
  let c k := normalCenter (β k) (δ k) (μ k) (√((α k)^2-(β k)^2))
  have hpos : 0 ≤ᶠ[atTop] K := by
    filter_upwards [hp] with k hk
    have ha := (abs_nonneg _).trans_lt hk.2
    exact div_nonneg (by positivity) (pow_nonneg (sqrt_nonneg _) _)
  obtain ⟨r,φ,hφ,hr⟩ := CompactSpace.tendsto_subseq (fun k ↦ (K k : EReal))
  have hf := hφ.tendsto_atTop
  have hQφ := hQ.comp hf
  have hPφ := hf.eventually hp
  have hLφ := hf.eventually hL
  have not_zero :
      ¬ Tendsto (fun k ↦ likelihood x (α (φ k)) (β (φ k)) (δ (φ k)) (μ (φ k)))
        atTop (𝓝 0) := fun h ↦ he.not_ge (ge_of_tendsto h hLφ)
  induction r using EReal.rec with
  | bot =>
    have hbad : Tendsto (fun k ↦ K (φ k)) atTop atBot := EReal.tendsto_coe_nhds_bot_iff.mp hr
    obtain ⟨k,hk,hk₀⟩ := ((hf.eventually hpos).and (hbad.eventually (eventually_lt_atBot (0:ℝ)))).exists
    exact (hk₀.not_ge hk).elim
  | top =>
    have ht : Tendsto (fun k ↦ K (φ k)) atTop atTop := EReal.tendsto_coe_nhds_top_iff.mp hr
    exact (not_zero (exploding_curvature_vanishes x hij hQφ ht hPφ)).elim
  | coe κ =>
    have hκ : Tendsto (fun k ↦ K (φ k)) atTop (𝓝 κ) := EReal.tendsto_coe.mp hr
    have hκ₀ : 0 ≤ κ := ge_of_tendsto hκ (hf.eventually hpos)
    have hκpos : 0 < κ := by
      by_contra! hh
      have hz : κ = 0 := le_antisymm hh hκ₀
      rw [hz] at hκ
      exact not_zero (vanishing_curvature_vanishes x i.isLt.pos hQφ hκ hPφ)
    obtain ⟨M,hM,hb⟩ := competitive_center_bounded x i he hκpos hQφ hκ hPφ hLφ
    have hc : ∀ᶠ k in atTop, c (φ k) ∈ Icc (-M) M := hb.mono
      fun _ hk ↦ abs_le.mp hk
    obtain ⟨c₀,_,ψ,hψ,hc₀⟩ := isCompact_Icc.tendsto_subseq' hc.frequently
    have hψt := hψ.tendsto_atTop
    have hcone := (hf.comp hψt).eventually hp
    have hcent : ∀ᶠ k in atTop, 0 < δ ((φ ∘ ψ) k) ∧ |β ((φ ∘ ψ) k)| < α ((φ ∘ ψ) k) ∧
        β ((φ ∘ ψ) k) = α ((φ ∘ ψ) k)*(c ((φ ∘ ψ) k)-μ ((φ ∘ ψ) k))/
          q (δ ((φ ∘ ψ) k)) (c ((φ ∘ ψ) k)-μ ((φ ∘ ψ) k)) :=
      hcone.mono fun _ hk ↦ ⟨hk.1,hk.2,center_relation hk.1 hk.2⟩
    exact ⟨κ,hκpos,c₀,φ ∘ ψ,hφ.comp hψ,hκ.comp hψt,hc₀,fun u ↦
      NIGNormalFace.normal_escaping_radius_face hκpos u (hQφ.comp hψt)
        (hκ.comp hψt) hc₀ hcent⟩

private def classified {n : ℕ} (x : Fin n → ℝ) (u : ℕ → Param) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ DetailedTrace x (u ∘ φ) L) ∨
      ExcessTrace x (u ∘ φ))

private theorem classified_of_subseq {n : ℕ} {x : Fin n → ℝ} {u : ℕ → Param}
    {φ : ℕ → ℕ} (hφ : StrictMono φ)
    (h : classified x (u ∘ φ)) : classified x u := by
  obtain ⟨ψ,hψ,h⟩ := h
  exact ⟨φ ∘ ψ,hφ.comp hψ,h⟩

private theorem classified_self {n : ℕ} {x : Fin n → ℝ} {u : ℕ → Param}
    {L ε : ℝ} (he : 0 < ε) (hc : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (ht : Tendsto (joint x ∘ u) atTop (𝓝 L)) (hT : DetailedTrace x u L) :
    classified x u :=
  ⟨id,strictMono_id,Or.inl ⟨L,he.trans_le (ge_of_tendsto ht hc),ht,hT⟩⟩

private theorem excess_self {n : ℕ} {x : Fin n → ℝ} {u : ℕ → Param}
    (hT : ExcessTrace x u) : classified x u := ⟨id,strictMono_id,Or.inr hT⟩

private theorem escaping_subseq {u : ℕ → Param} (hu : escaping u)
    {φ : ℕ → ℕ} (hφ : StrictMono φ) : escaping (u ∘ φ) := by
  rintro ⟨p,hp,ψ,hψ,ht⟩
  exact hu ⟨p,hp,φ ∘ ψ,hφ.comp hψ,ht⟩

private theorem subseq_extended (f : ℕ → ℝ) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      (Tendsto (f ∘ φ) atTop atBot ∨ Tendsto (f ∘ φ) atTop atTop ∨
        ∃ a : ℝ, Tendsto (f ∘ φ) atTop (𝓝 a)) := by
  obtain ⟨r,φ,hφ,ht⟩ := CompactSpace.tendsto_subseq (fun k ↦ (f k : EReal))
  refine ⟨φ,hφ,?_⟩
  induction r using EReal.rec with
  | bot => exact Or.inl (EReal.tendsto_coe_nhds_bot_iff.mp ht)
  | top => exact Or.inr (Or.inl (EReal.tendsto_coe_nhds_top_iff.mp ht))
  | coe a => exact Or.inr (Or.inr ⟨a,EReal.tendsto_coe.mp ht⟩)

private theorem subseq_nonnegative (f : ℕ → ℝ) (hf : 0 ≤ᶠ[atTop] f) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      (Tendsto (f ∘ φ) atTop atTop ∨ ∃ a ≥ 0, Tendsto (f ∘ φ) atTop (𝓝 a)) := by
  obtain ⟨φ,hφ,h | h | ⟨a,ha⟩⟩ := subseq_extended f
  · obtain ⟨k,hk,hk₀⟩ := ((hφ.tendsto_atTop.eventually hf).and
      (h.eventually (eventually_lt_atBot (0:ℝ)))).exists
    exact (hk₀.not_ge hk).elim
  · exact ⟨φ,hφ,Or.inl h⟩
  · exact ⟨φ,hφ,Or.inr ⟨a,ge_of_tendsto ha (hφ.tendsto_atTop.eventually hf),ha⟩⟩

private theorem subseq_bounded {f : ℕ → ℝ} {a b : ℝ}
    (hf : ∀ᶠ k in atTop, f k ∈ Icc a b) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ r ∈ Icc a b,
      Tendsto (f ∘ φ) atTop (𝓝 r) := by
  obtain ⟨r,hr,φ,hφ,ht⟩ := isCompact_Icc.tendsto_subseq' hf.frequently
  exact ⟨φ,hφ,r,hr,ht⟩

private theorem bad_zero {n : ℕ} {x : Fin n → ℝ} {u : ℕ → Param}
    {ε : ℝ} (he : 0 < ε) (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hzero : Tendsto (joint x ∘ u) atTop (𝓝 0)) : False :=
  he.not_ge (ge_of_tendsto hzero hL)

private theorem normal_classified {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε : ℝ}
    (he : 0 < ε) (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hQ : Tendsto (fun k ↦ q (u k).2.2.1 (u k).2.2.2) atTop atTop) :
    classified x u := by
  obtain ⟨κ,hκ,c,φ,hφ,hK,hc,hd⟩ :=
    normal_parameter_subsequence x hij he hQ hp hL
  apply classified_of_subseq hφ
  exact classified_self he (hφ.tendsto_atTop.eventually hL)
    (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hd (x i)) (.normal κ c hκ (hQ.comp hφ.tendsto_atTop) hK hc hd rfl)

private theorem bounded_shape_classified {n : ℕ} (x : Fin n → ℝ)
    {u : ℕ → Param} {ε a b d z : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u)
    (hα : Tendsto (fun k ↦ (u k).1) atTop (𝓝 a))
    (hβ : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b))
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 d))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) (hd : 0 < d) :
    classified x u := by
  have hb : |b| ≤ a := le_of_tendsto_of_tendsto hβ.abs hα
    (hp.mono fun _ hk ↦ hk.2.le)
  have ha : 0 ≤ a := (abs_nonneg _).trans hb
  have hbe : |b| = a := by
    by_contra hne
    have hθ : Tendsto u atTop (𝓝 (a,b,d,z)) :=
      hα.prodMk_nhds (hβ.prodMk_nhds (hδ.prodMk_nhds hμ))
    exact hescape ⟨(a,b,d,z),⟨hd,lt_of_le_of_ne hb hne⟩,id,strictMono_id,hθ⟩
  have ht (y : ℝ) :=
    NIGFaces.bounded_shape_face ha hd hα hβ hδ (tendsto_const_nhds.sub hμ (f := fun _ ↦ y))
      (hp.mono fun _ hk ↦ (abs_nonneg _).trans hk.2.le)
  exact classified_self he hL (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ ht (x i))
    (.boundedShape a b d z ha hbe hd hα hβ hδ hμ ht rfl)

private theorem half_mass_classified {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {u : ℕ → Param} {ε a b z : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible) (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hα : Tendsto (fun k ↦ (u k).1) atTop (𝓝 a))
    (hβ : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b))
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) :
    classified x u := by
  have hb : |b| ≤ a := le_of_tendsto_of_tendsto hβ.abs hα
    (hp.mono fun _ hk ↦ hk.2.le)
  have ha : 0 ≤ a := (abs_nonneg _).trans hb
  by_cases hgt : n < 2*NIGCollapse.multiplicity x z
  · exact excess_self (.boundedShape z a b hgt ha hb hα hβ hδ hμ
      (NIG2Contact.bounded_shape_collapse_normalized x ha hα hβ hδ hμ hp))
  have hm : n = 2*NIGCollapse.multiplicity x z := by
    by_contra hne
    exact bad_zero he hL (NIG2Contact.bounded_shape_subcritical_vanishes x
      (lt_of_le_of_ne (le_of_not_gt hgt) (Ne.symm hne)) ha hα hβ hδ hμ hp)
  have ht := half_contact_likelihood x hm ha hα hβ hδ hμ hp
  let v k := (z-(u k).2.2.2)/(u k).2.2.1
  let A k := 1+(v k)^2
  let m := NIGCollapse.multiplicity x z
  let M := √(max 0 ((halfValue x z a b+1)/ε))
  have hmpos : m ≠ 0 := by dsimp [m]; omega
  have hbnd : ∀ᶠ k in atTop, v k ∈ Icc (-M) M := by
    have hv := ht.eventually (eventually_lt_nhds (lt_add_one (halfValue x z a b)))
    filter_upwards [hv,hL] with k hk hℓ
    have hA : 1 ≤ A k := by dsimp [A]; nlinarith only [sq_nonneg (v k)]
    have hU : ε*A k ≤ (A k)^m*joint x (u k) := by
      rw [mul_comm ε]
      exact mul_le_mul (le_self_pow₀ hA hmpos) hℓ he.le
        (pow_nonneg (zero_le_one.trans hA) _)
    have hV : A k ≤ (halfValue x z a b+1)/ε := (le_div_iff₀ he).2 (by simpa only [mul_comm ε] using hU.trans hk.le)
    have hv2 : (v k)^2 ≤ max 0 ((halfValue x z a b+1)/ε) := by
      refine le_trans ?_ (le_max_right _ _)
      dsimp [A] at hV
      linarith only [hV]
    exact abs_le.mp (by simpa only [sqrt_sq_eq_abs] using sqrt_le_sqrt hv2)
  obtain ⟨φ,hφ,v₀,_,hv⟩ := subseq_bounded hbnd
  have hf := hφ.tendsto_atTop
  have hden := ((hv.pow 2).const_add 1).pow m
  have hlim := (ht.comp hf).div hden (by positivity)
  let L := halfValue x z a b/(1+v₀^2)^m
  have hLt : Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) := by
    refine hlim.congr fun k ↦ ?_
    change (A (φ k))^m*joint x (u (φ k))/(A (φ k))^m = _
    have hA : 0 < A (φ k) := by dsimp [A]; positivity
    simp only [Function.comp_apply]
    field_simp
  have bound := NIG2Contact.half_contact_limit_le x hm ha (hα.comp hf) (hβ.comp hf)
    (hδ.comp hf) (hμ.comp hf) (hf.eventually hp) hLt
  exact ⟨φ,hφ,Or.inl ⟨L,he.trans_le (ge_of_tendsto hLt (hf.eventually hL)),hLt,
    .halfMass z a b v₀ hm ha hb (hα.comp hf) (hβ.comp hf) (hδ.comp hf) (hμ.comp hf) hv rfl bound⟩⟩

private theorem third_joint_from_peak {n : ℕ} (x : Fin n → ℝ)
    {α δ t μ : ℕ → ℝ} {z T M : ℝ} (hside : ∀ i, z ≤ x i)
    (hm : n = 3*NIGCollapse.multiplicity x z)
    (hα : Tendsto α atTop atTop) (hδ : Tendsto δ atTop (𝓝 0))
    (ht : Tendsto t atTop (𝓝 T)) (hμ : Tendsto μ atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) atTop (𝓝 0))
    (hδpos : ∀ᶠ k in atTop, 0 < δ k)
    (hpeak : Tendsto (fun k ↦ (α k*(δ k)^2)*density (α k) (α k-t k) (δ k) (z-μ k))
      atTop (𝓝 M)) :
    Tendsto (fun k ↦ likelihood x (α k) (α k-t k) (δ k) (μ k))
      atTop (𝓝 (M^(NIGCollapse.multiplicity x z)*
        ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (x i-z))) := by
  classical
  let r k := √(α k*(δ k)^2)
  let F k i := density (α k) (α k-t k) (δ k) (x i-μ k)
  let L i := if x i = z then M else thirdRemote T (x i-z)
  have hr : ∀ᶠ k in atTop, 0 < r k := by
    filter_upwards [hδpos,hα.eventually (eventually_gt_atTop (0:ℝ))] with k hd ha
    exact sqrt_pos.2 (by positivity)
  have hlim := critical_product_limit x z 2 hr hm F L (by
    intro i
    by_cases hi : x i = z
    · simp only [ite_eq_left hi, F,L,hi,ite_true]
      apply hpeak.congr'
      filter_upwards [hδpos,hα.eventually (eventually_gt_atTop (0:ℝ))] with k hd ha
      rw [show (r k)^2 = α k*(δ k)^2 from sq_sqrt (by positivity)]
    · simp only [ite_eq_right hi, F,L]
      have hd : 0 < x i-z := sub_pos.mpr (lt_of_le_of_ne (hside i) (Ne.symm hi))
      have hy : Tendsto (fun k ↦ x i-μ k) atTop (𝓝 (x i-z)) := tendsto_const_nhds.sub hμ
      simpa only [thirdRemote,r,zero_div,zero_add,zero_mul,mul_zero,sqrt_zero,sub_zero] using
        favored_side_factor hd hα hδ ht hh hy hδpos)
  have hprod : (∏ i, L i) = M^(NIGCollapse.multiplicity x z)*
      ∏ i ∈ univ.filter (fun i ↦ x i ≠ z), thirdRemote T (x i-z) := by
    rw [← prod_filter_mul_prod_filter_not univ (fun i ↦ x i = z)]
    congr 1
    · exact (prod_congr rfl fun i hi ↦ ite_eq_left (mem_filter.mp hi).2).trans (prod_const _)
    · exact prod_congr rfl fun i hi ↦ ite_eq_right (mem_filter.mp hi).2
  rw [hprod] at hlim
  exact hlim

private theorem third_limit_le {n : ℕ} (x : Fin n → ℝ) {z M T : ℝ}
    (hs : ∀ i, z ≤ x i) (hT : 0 ≤ T)
    (hM₀ : 0 ≤ M) (hM : M ≤ √(27*exp (-3)/(2*π))) :
    M^(NIGCollapse.multiplicity x z)*∏ i ∈ univ.filter (fun i ↦ x i ≠ z),
      thirdRemote T (x i-z) ≤ thirdValue x z := by
  classical
  unfold thirdValue
  refine mul_le_mul (pow_le_pow_left₀ hM₀ hM _) ?_ ?_ (by positivity)
  · apply Finset.prod_le_prod₀ (fun i _ ↦ by unfold thirdRemote; positivity)
    intro i hi
    have hd := sub_nonneg.mpr (hs i)
    rw [abs_of_nonneg hd]
    unfold thirdRemote
    apply mul_le_mul_of_nonneg_left _ (sqrt_nonneg _)
    rw [zero_mul,neg_zero,exp_zero]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg hT hd))
  · exact prod_nonneg (fun i _ ↦ by unfold thirdRemote; positivity)

private theorem subseq_offset (f : ℕ → ℝ) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      (Tendsto (fun k ↦ |f (φ k)|) atTop atTop ∨ ∃ a : ℝ, Tendsto (f ∘ φ) atTop (𝓝 a)) := by
  obtain ⟨φ,hφ,h | h | ⟨a,ha⟩⟩ := subseq_extended f
  · refine ⟨φ,hφ,Or.inl (tendsto_atTop_mono' atTop ?_ (tendsto_neg_atBot_atTop.comp h))⟩
    exact Eventually.of_forall fun k ↦ neg_le_abs (f (φ k))
  · refine ⟨φ,hφ,Or.inl (tendsto_atTop_mono' atTop ?_ h)⟩
    exact Eventually.of_forall fun k ↦ le_abs_self (f (φ k))
  · exact ⟨φ,hφ,Or.inr ⟨a,ha⟩⟩

private theorem third_positive_subseq {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {α δ t μ : ℕ → ℝ} {z T ε : ℝ} (he : 0 < ε)
    (hside : ∀ i, z ≤ x i) (hm : n = 3*NIGCollapse.multiplicity x z) (hT : 0 ≤ T)
    (hα : Tendsto α atTop atTop) (hδ : Tendsto δ atTop (𝓝 0))
    (ht : Tendsto t atTop (𝓝 T)) (hμ : Tendsto μ atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ α k*(δ k)^2) atTop (𝓝 0))
    (hp : ∀ᶠ k in atTop, 0 < δ k ∧ |α k-t k| < α k)
    (hL : ∀ᶠ k in atTop, ε ≤ likelihood x (α k) (α k-t k) (δ k) (μ k)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ L > 0, L ≤ thirdValue x z ∧
      Tendsto (fun k ↦ likelihood x (α (φ k)) (α (φ k)-t (φ k)) (δ (φ k)) (μ (φ k)))
        atTop (𝓝 L) ∧ thirdRegime z 1 (fun k ↦
          (α (φ k), α (φ k)-t (φ k), δ (φ k), μ (φ k))) := by
  let m := NIGCollapse.multiplicity x z
  let a k := α k*δ k
  let h k := α k*(δ k)^2
  have hm₀ : m ≠ 0 := by dsimp [m]; omega
  have hSa : m < n := by dsimp [m]; omega
  have ha₀ : 0 ≤ᶠ[atTop] a := by
    filter_upwards [hp] with k hk
    exact mul_nonneg ((abs_nonneg _).trans hk.2.le) hk.1.le
  obtain ⟨φ,hφ,ha | ⟨a₀,ha₀,ha⟩⟩ := subseq_nonnegative a ha₀
  · let w k := (z-μ (φ k))/h (φ k)
    obtain ⟨ψ,hψ,hwoff | ⟨w₀,hw⟩⟩ := subseq_offset w
    · let τ := φ ∘ ψ
      have hf := (hφ.comp hψ).tendsto_atTop
      have hpp := hf.eventually hp
      have hzero := NIG2Contact.large_a_escaping_offset_vanishes hwoff hpp
      have hlim := third_joint_from_peak x hside hm (hα.comp hf) (hδ.comp hf)
        (ht.comp hf) (hμ.comp hf) (hh.comp hf) (hpp.mono fun _ hk ↦ hk.1) hzero
      rw [zero_pow hm₀,zero_mul] at hlim
      exact (he.not_ge (ge_of_tendsto hlim (hf.eventually hL))).elim
    · let τ := φ ∘ ψ
      have hτ := hφ.comp hψ
      have hf := hτ.tendsto_atTop
      have hpp := hf.eventually hp
      have hA := ha.comp hψ.tendsto_atTop
      have peak_positive : 0 < w₀ := by
        by_contra! hnon
        have hzero : Tendsto (fun k ↦ h (τ k)*
            density (α (τ k)) (α (τ k)-t (τ k)) (δ (τ k)) (z-μ (τ k))) atTop (𝓝 0) := by
          rcases lt_or_eq_of_le hnon with hneg | heq
          · exact NIG2Contact.large_a_negative_offset_vanishes hneg hA (hα.comp hf)
              (hh.comp hf) (ht.comp hf) hw hpp
          · rw [heq] at hw
            exact NIG2Contact.large_a_zero_offset_vanishes hA (hh.comp hf) (ht.comp hf) hw hpp
        have hlim := third_joint_from_peak x hside hm (hα.comp hf) (hδ.comp hf)
          (ht.comp hf) (hμ.comp hf) (hh.comp hf) (hpp.mono fun _ hk ↦ hk.1) hzero
        rw [zero_pow hm₀,zero_mul] at hlim
        exact he.not_ge (ge_of_tendsto hlim (hf.eventually hL))
      have hlim := third_large_contact_likelihood x hside hm peak_positive
        (hα.comp hf) hA (hδ.comp hf) (ht.comp hf) (hμ.comp hf) (hh.comp hf) hw
        (hpp.mono fun _ hk ↦ hk.1)
      exact ⟨τ,hτ,_,he.trans_le (ge_of_tendsto hlim (hf.eventually hL)),
        third_limit_le x hside hT (by positivity) (NIGContactPeak.large_peak_upper peak_positive),hlim,
        Or.inr ⟨hA,w₀,peak_positive,by simp only [one_mul]; exact hw⟩⟩
  · have hfp := hφ.tendsto_atTop
    have ha' : 0 < a₀ := by
      by_contra! h
      rw [le_antisymm h ha₀] at ha
      have hzero := NIG2Contact.small_a_subcritical_vanishes x hm.ge hSa
        (hα.comp hfp) (hδ.comp hfp) (hμ.comp hfp) ha (hfp.eventually hp)
      exact he.not_ge (ge_of_tendsto hzero (hfp.eventually hL))
    let w k := (z-μ (φ k))/δ (φ k)
    obtain ⟨ψ,hψ,hwoff | ⟨w₀,hw⟩⟩ := subseq_offset w
    · have hf := (hφ.comp hψ).tendsto_atTop
      have hpp := hf.eventually hp
      have hzero := NIG2Contact.finite_a_escaping_offset_vanishes (ha.comp hψ.tendsto_atTop) hwoff hpp
      have hlim := third_joint_from_peak x hside hm (hα.comp hf) (hδ.comp hf)
        (ht.comp hf) (hμ.comp hf) (hh.comp hf) (hpp.mono fun _ hk ↦ hk.1) hzero
      rw [zero_pow hm₀,zero_mul] at hlim
      exact (he.not_ge (ge_of_tendsto hlim (hf.eventually hL))).elim
    · let τ := φ ∘ ψ
      have hτ := hφ.comp hψ
      have hf := hτ.tendsto_atTop
      have hlim := third_finite_contact_likelihood x hside hm ha'
        (hα.comp hf) (ha.comp hψ.tendsto_atTop) (hδ.comp hf) (ht.comp hf) (hμ.comp hf) hw
        ((hf.eventually hp).mono fun _ hk ↦ hk.1)
      have hP := NIGContactPeak.finite_peak_upper ha' w₀
      have hpos : 0 ≤ NIGContactPeak.finitePeak a₀ w₀ := by
        have harg : 0 ≤ a₀*√(1+w₀^2) := by positivity
        have hs := (NIGBessel.scaled_small_bounds harg).1
        have hn := zero_le_one.trans hs
        unfold NIGContactPeak.finitePeak NIGBessel.K1
        positivity
      exact ⟨τ,hτ,_,he.trans_le (ge_of_tendsto hlim (hf.eventually hL)),
        third_limit_le x hside hT hpos hP,hlim,
        Or.inl ⟨a₀,ha',w₀,ha.comp hψ.tendsto_atTop,by simp only [one_mul]; exact hw⟩⟩


private theorem abs_oriented {s y : ℝ} (hs : s = 1 ∨ s = -1) : |s*y| = |y| := by
  rcases hs with rfl | rfl <;> simp

private theorem orient_density {s : ℝ} (hs : s = 1 ∨ s = -1) (α β δ y : ℝ) :
    density α (s*β) δ (s*y) = density α β δ y := by
  rcases hs with rfl | rfl
  · simp
  · simpa only [neg_one_mul] using density_reflect α β δ y

private theorem orient_limits {u : ℕ → Param} {s : ℝ} (hs : s = 1 ∨ s = -1)
    (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1) :
    ∀ᶠ k in atTop, s*(u k).2.1 = |(u k).2.1| :=
  hsg.mono fun _ hk ↦ (abs_of_nonneg hk).symm.trans (abs_oriented hs)

private theorem ig_classified {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {s h T z ε : ℝ} (he : 0 < ε) (hs : s = 1 ∨ s = -1)
    (hh₀ : 0 < h) (hT : 0 ≤ T)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (ht : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 T))
    (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 h)) :
    classified x u := by
  let t k := (u k).1-|(u k).2.1|
  have ho := orient_limits hs hsg
  have hp' : ∀ᶠ k in atTop, 0 < (u k).2.2.1 ∧ |(u k).1-t k| < (u k).1 := by
    filter_upwards [hp] with k hk
    have heq : (u k).1-t k = |(u k).2.1| := by dsimp [t]; ring
    exact ⟨hk.1,by rw [heq,abs_abs]; exact hk.2⟩
  have hd (y : ℝ) :
      Tendsto (fun k ↦ density (u k).1 (u k).2.1 (u k).2.2.1 (y-(u k).2.2.2)) atTop
        (𝓝 (NIGFaces.igDensity h T (s*(y-z)))) := by
    have hr := NIGFaces.regular_ig_face hh₀ hα hδ ht hh
      ((tendsto_const_nhds.sub hμ (f := fun _ ↦ y)).const_mul s) hp'
    refine hr.congr' ?_
    filter_upwards [ho] with k hk
    have heq : (u k).1-t k = s*(u k).2.1 := by dsimp [t]; rw [hk]; ring
    rw [heq, orient_density hs]
  exact classified_self he hL (tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦ hd (x i))
    (.inverseGaussian s h T z hs hh₀ hT hα hδ hμ hh ht hsg hd rfl)

private theorem large_excess_classified {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {z ε : ℝ} (he : 0 < ε)
    (hm : n < 2*NIGCollapse.multiplicity x z ∨
      (extreme x z ∧ n < 3*NIGCollapse.multiplicity x z))
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 0)) :
    classified x u :=
  excess_self (.largeShape z hm hα hδ hμ hh
    ((NIG2Contact.competitive_iff_pathWeight x hα hδ hμ hp).1 ⟨ε,he,hL⟩))

private theorem favored_side_of_competitive {n : ℕ} (x : Fin n → ℝ) {u : ℕ → Param}
    {s z ε : ℝ} (he : 0 < ε) (hs : s = 1 ∨ s = -1)
    (hm : 2*NIGCollapse.multiplicity x z ≤ n)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) :
    (∀ a : Fin n, 0 ≤ s*(x a-z)) ∧ extreme x z := by
  have hside (a : Fin n) : 0 ≤ s*(x a-z) := by
    by_contra! hneg
    have hne : x a ≠ z := by intro h; rw [h,sub_self,mul_zero] at hneg; exact hneg.false
    have hdist := ((tendsto_const_nhds.sub hμ (f := fun _ ↦ x a)).const_mul s).eventually
      (eventually_lt_nhds hneg)
    have hwrong : ∀ᶠ k in atTop, (u k).2.1*(x a-(u k).2.2.2) ≤ 0 := by
      filter_upwards [hsg,hdist] with k hk hd
      have ht := mul_nonpos_of_nonneg_of_nonpos hk hd.le
      rcases hs with rfl | rfl
      · simpa using ht
      · simpa only [neg_mul, mul_neg, neg_neg, one_mul] using ht
    exact bad_zero he hL (NIG2Contact.wrong_side_subcritical_vanishes x hne hm
      hα hδ hμ hwrong hp)
  have hext : extreme x z := by
    rcases hs with rfl | rfl
    · exact Or.inl fun a ↦ sub_nonneg.mp (by simpa using hside a)
    · exact Or.inr fun a ↦ sub_nonpos.mp (by simpa using hside a)
  exact ⟨hside,hext⟩

private theorem third_classified {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (_hij : x i < x j) {u : ℕ → Param} {s T z ε : ℝ} (he : 0 < ε)
    (hs : s = 1 ∨ s = -1) (hT : 0 ≤ T)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z))
    (ht : Tendsto (fun k ↦ (u k).1-|(u k).2.1|) atTop (𝓝 T))
    (hh : Tendsto (fun k ↦ (u k).1*(u k).2.2.1^2) atTop (𝓝 0)) :
    classified x u := by
  classical
  let y a := s*x a
  let z' := s*z
  let μ' k := s*(u k).2.2.2
  let t k := (u k).1-|(u k).2.1|
  by_cases hm₂ : n < 2*NIGCollapse.multiplicity x z
  · exact large_excess_classified x he (Or.inl hm₂) hp hL hα hδ hμ hh
  obtain ⟨hside,hext⟩ := favored_side_of_competitive x he hs (le_of_not_gt hm₂)
    hp hL hsg hα hδ hμ
  by_cases hm₃ : n < 3*NIGCollapse.multiplicity x z
  · exact large_excess_classified x he (Or.inr ⟨hext,hm₃⟩) hp hL hα hδ hμ hh
  have hm : n = 3*NIGCollapse.multiplicity x z := by
    by_contra hne
    have htb := ht.eventually (eventually_lt_nhds (lt_add_one T))
    exact bad_zero he hL (NIG2Contact.bounded_rate_subcritical_vanishes x
      (lt_of_le_of_ne (le_of_not_gt hm₃) (Ne.symm hne)) hα hδ hμ hh
      (htb.mono fun _ hk ↦ hk.le) hp)
  have hy (a : Fin n) : y a = z' ↔ x a = z := by
    rcases hs with rfl | rfl <;> simp [y,z']
  have hm' : NIGCollapse.multiplicity y z' = NIGCollapse.multiplicity x z := by
    unfold NIGCollapse.multiplicity
    congr 1
    exact filter_congr fun a _ ↦ hy a
  have hside' : ∀ a, z' ≤ y a := fun a ↦ sub_nonneg.mp (by
    dsimp [y,z']
    rw [← mul_sub]
    exact hside a)
  have ht' : ∀ᶠ k in atTop, (u k).1-t k = s*(u k).2.1 :=
    (orient_limits hs hsg).mono fun k hk ↦ by dsimp [t]; rw [hk]; ring
  have hp' : ∀ᶠ k in atTop, 0 < (u k).2.2.1 ∧ |(u k).1-t k| < (u k).1 := by
    filter_upwards [hp,ht'] with k hk ht
    exact ⟨hk.1,by rw [ht,abs_oriented hs]; exact hk.2⟩
  have heq : ∀ᶠ k in atTop, likelihood y (u k).1 ((u k).1-t k) (u k).2.2.1 (μ' k) =
      joint x (u k) := by
    filter_upwards [ht'] with k ht
    unfold joint likelihood
    apply prod_congr rfl
    intro a _
    rw [ht]
    change density (u k).1 (s*(u k).2.1) (u k).2.2.1 (s*x a-s*(u k).2.2.2) = _
    rw [← mul_sub,orient_density hs]
  have hL' : ∀ᶠ k in atTop, ε ≤ likelihood y (u k).1 ((u k).1-t k) (u k).2.2.1 (μ' k) := by
    filter_upwards [hL,heq] with k hk heq
    rwa [heq]
  obtain ⟨φ,hφ,L,hLpos,hU,hlim,hr⟩ := third_positive_subseq y i.isLt.pos he hside'
    (hm'.symm ▸ hm) hT hα hδ ht (hμ.const_mul s) hh hp' hL'
  have hsame : thirdValue y z' = thirdValue x z := by
    unfold thirdValue
    rw [hm',show (univ.filter (fun a ↦ y a ≠ z')) = univ.filter (fun a ↦ x a ≠ z) from
      filter_congr fun a _ ↦ not_congr (hy a)]
    congr 1
    apply prod_congr rfl
    intro a _
    change thirdRemote 0 |s*x a-s*z| = _
    rw [← mul_sub,abs_oriented hs]
  have hf := hφ.tendsto_atTop
  have hlim' : Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) := hlim.congr' (hf.eventually heq)
  have hreg : thirdRegime z s (u ∘ φ) := by
    simpa only [thirdRegime,one_mul,μ',z',mul_sub,Function.comp_apply] using hr
  have hsg' := hf.eventually hsg
  have hexa := third_contact_exact_product x hs hside hm (hf.eventually hp) hsg'
    (hα.comp hf) (hδ.comp hf) (hμ.comp hf) (hh.comp hf) (ht.comp hf)
  have hexact : ThirdProduct x (u ∘ φ) z s T L := by
    rcases hreg with ⟨a,ha,v,hA,hv⟩ | ⟨hA,w,hw,hW⟩
    · exact Or.inl ⟨a,ha,v,hA,hv,tendsto_nhds_unique hlim' (hexa.1 a ha v hA hv)⟩
    · exact Or.inr ⟨hA,w,hw,hW,tendsto_nhds_unique hlim' (hexa.2 w hw hA hW)⟩
  exact ⟨φ,hφ,Or.inl ⟨L,hLpos,hlim',
    .thirdMass z s T hs hside hm (hα.comp hf) (hδ.comp hf) (hμ.comp hf) (hh.comp hf)
      hT (ht.comp hf) hreg (hU.trans_eq hsame) hsg' hexact⟩⟩

private theorem choose_orientation (u : ℕ → Param) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ s : ℝ, (s = 1 ∨ s = -1) ∧
      ∀ᶠ k in atTop, 0 ≤ s*(u (φ k)).2.1 := by
  by_cases h : ∃ᶠ k in atTop, 0 ≤ (u k).2.1
  · obtain ⟨φ,hφ,hh⟩ := extraction_of_frequently_atTop h
    exact ⟨φ,hφ,1,Or.inl rfl,Eventually.of_forall fun k ↦ by simpa using hh k⟩
  · refine ⟨id,strictMono_id,-1,Or.inr rfl,?_⟩
    have hneg := not_frequently.mp h
    filter_upwards [hneg] with k hk
    simpa only [id_eq, neg_one_mul, neg_nonneg] using (le_of_not_ge hk)


private theorem small_scale_oriented {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {s z ε M : ℝ}
    (he : 0 < ε) (hM : 0 < M) (hs : s = 1 ∨ s = -1)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hsg : ∀ᶠ k in atTop, 0 ≤ s*(u k).2.1)
    (hbounded : ∀ᶠ k in atTop, (u k).2.2.1 ≤ M ∧ |(u k).2.2.2| ≤ M)
    (hα : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (hδ : Tendsto (fun k ↦ (u k).2.2.1) atTop (𝓝 0))
    (hμ : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 z)) :
    classified x u := by
  let h k := (u k).1*(u k).2.2.1^2
  let t k := (u k).1-|(u k).2.1|
  have hpos : ∀ᶠ k in atTop, 0 < h k := by
    filter_upwards [hp] with k hk
    exact mul_pos ((abs_nonneg _).trans_lt hk.2) (pow_pos hk.1 _)
  have htpos : ∀ᶠ k in atTop, 0 < t k := hp.mono fun _ hk ↦ sub_pos.mpr hk.2
  obtain ⟨φ,hφ,hh | ⟨h₀,hh₀,hh⟩⟩ := subseq_nonnegative h (hpos.mono fun _ hk ↦ hk.le)
  all_goals
    apply classified_of_subseq hφ
    have hf := hφ.tendsto_atTop
    have hp' := hf.eventually hp
    have hL' := hf.eventually hL
  · let r k := t (φ k)/h (φ k)
    have hnon : 0 ≤ᶠ[atTop] r := by
      filter_upwards [hf.eventually hpos,hf.eventually htpos] with k hh ht
      exact div_nonneg ht.le hh.le
    obtain ⟨ψ,hψ,hr | ⟨R,hR,hr⟩⟩ := subseq_nonnegative r hnon
    all_goals
      have hψt := hψ.tendsto_atTop
      have hpp := hψt.eventually hp'
      have hLL := hψt.eventually hL'
    · exact (bad_zero he hLL (NIG2Contact.exploding_rate_ratio_vanishes x hij
        zero_lt_one ((hh.comp hψt).eventually (eventually_ge_atTop (1:ℝ))) hr hpp)).elim
    · exact (bad_zero he hLL (NIG2Contact.exploding_h_bounded_ratio_vanishes x hij
        hM (zero_le_one.trans (le_add_of_nonneg_left hR))
        ((hf.comp hψt).eventually hbounded) (hh.comp hψt)
        ((hr.eventually (eventually_lt_nhds (lt_add_one R))).mono fun _ hk ↦ hk.le) hpp)).elim
  · obtain ⟨ψ,hψ,ht | ⟨T,hT,ht⟩⟩ := subseq_nonnegative (t ∘ φ)
      (hf.eventually (htpos.mono fun _ hk ↦ hk.le))
    all_goals
      apply classified_of_subseq hψ
      have hψt := hψ.tendsto_atTop
      have htseq := hf.comp hψt
      have hp'' := htseq.eventually hp
      have hL'' := htseq.eventually hL
      have hα' := hα.comp htseq
      have hδ' := hδ.comp htseq
      have hμ' := hμ.comp htseq
      have hsg' := htseq.eventually hsg
      have hh' := hh.comp hψt
    · by_cases hzero : h₀ = 0
      · rw [hzero] at hh'
        by_cases hm₂ : n < 2*NIGCollapse.multiplicity x z
        · exact large_excess_classified x he (Or.inl hm₂) hp'' hL'' hα' hδ' hμ' hh'
        have hext := (favored_side_of_competitive x he hs (le_of_not_gt hm₂)
          hp'' hL'' hsg' hα' hδ' hμ').2
        by_cases hm₃ : n < 3*NIGCollapse.multiplicity x z
        · exact large_excess_classified x he (Or.inr ⟨hext,hm₃⟩) hp'' hL'' hα' hδ' hμ' hh'
        have hex : ∃ a, x a ≠ z := by
          by_contra! hex
          exact hij.ne ((hex i).trans (hex j).symm)
        obtain ⟨a,ha⟩ := hex
        exact (bad_zero he hL'' (NIG2Contact.exploding_rate_subcritical_vanishes x ha
          (le_of_not_gt hm₃) hα' hδ' hμ' hh' ht hp'')).elim
      · have hhpos := lt_of_le_of_ne hh₀ (Ne.symm hzero)
        have hR := ht.atTop_mul_pos (inv_pos.mpr hhpos) (hh'.inv₀ hzero)
        have hrt : Tendsto (fun k ↦ t (φ (ψ k))/h (φ (ψ k))) atTop atTop :=
          hR.congr fun _ ↦ (div_eq_mul_inv _ _).symm
        exact (bad_zero he hL'' (NIG2Contact.exploding_rate_ratio_vanishes x hij
          (half_pos hhpos) ((hh'.eventually (eventually_gt_nhds (half_lt_self hhpos))).mono
            fun _ hk ↦ hk.le) hrt hp'')).elim
    · rcases eq_or_lt_of_le hh₀ with hz | hpos
      · rw [← hz] at hh'
        exact third_classified x hij he hs hT hp'' hL'' hsg' hα' hδ' hμ' ht hh'
      · exact ig_classified x he hs hpos hT hp'' hL'' hsg' hα' hδ' hμ' ht hh'

private theorem bounded_radius_classified {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε M : ℝ}
    (he : 0 < ε) (hM : 0 < M)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u)
    (hQ : ∀ᶠ k in atTop, q (u k).2.2.1 (u k).2.2.2 ≤ M) :
    classified x u := by
  let a k := (u k).1
  let b k := (u k).2.1
  let d k := (u k).2.2.1
  let z k := (u k).2.2.2
  have hbd : ∀ᶠ k in atTop, d k ≤ M ∧ |z k| ≤ M := by
    filter_upwards [hp,hQ] with k hk hq
    have h₁ : d k ≤ q (d k) (z k) := by
      unfold q
      rw [le_sqrt hk.1.le (by positivity)]
      linarith only [sq_nonneg (z k)]
    have h₂ : |z k| ≤ q (d k) (z k) := by
      unfold q
      rw [le_sqrt (abs_nonneg _) (by positivity),sq_abs]
      linarith only [sq_nonneg (d k)]
    exact ⟨h₁.trans hq,h₂.trans hq⟩
  have hd : ∀ᶠ k in atTop, d k ∈ Icc 0 M := by
    filter_upwards [hp,hbd] with k hk hb
    exact ⟨hk.1.le,hb.1⟩
  have hz : ∀ᶠ k in atTop, z k ∈ Icc (-M) M := hbd.mono fun _ hk ↦ abs_le.mp hk.2
  obtain ⟨φ,hφ,d₀,hd₀,hδ⟩ := subseq_bounded hd
  obtain ⟨ψ,hψ,z₀,_,hμ⟩ := subseq_bounded (hφ.tendsto_atTop.eventually hz)
  let τ := φ ∘ ψ
  have hτ := hφ.comp hψ
  have hf := hτ.tendsto_atTop
  have hapos : 0 ≤ᶠ[atTop] (a ∘ τ) := (hf.eventually hp).mono fun _ hk ↦
    (abs_nonneg _).trans hk.2.le
  obtain ⟨χ,hχ,hα | ⟨a₀,ha₀,hα⟩⟩ := subseq_nonnegative (a ∘ τ) hapos
  all_goals
    apply classified_of_subseq (hτ.comp hχ)
    have hχt := hχ.tendsto_atTop
    have hψt := hψ.tendsto_atTop
    have hsub := hf.comp hχt
    have hδ' := hδ.comp (hψt.comp hχt)
    have hμ' := hμ.comp hχt
    have hpp := hsub.eventually hp
    have hLL := hsub.eventually hL
    have hesc := escaping_subseq hescape (hτ.comp hχ)
  · rcases eq_or_lt_of_le hd₀.1 with hd | hd
    · rw [← hd] at hδ'
      obtain ⟨ω,hω,s,hs,hsg⟩ := choose_orientation (u ∘ (τ ∘ χ))
      apply classified_of_subseq hω
      have hωt := hω.tendsto_atTop
      exact small_scale_oriented x hij he hM hs
        (hωt.eventually hpp) (hωt.eventually hLL) hsg
        ((hsub.comp hωt).eventually hbd) (hα.comp hωt) (hδ'.comp hωt) (hμ'.comp hωt)
    · have hδb : ∀ᶠ k in atTop, d₀/2 ≤ d ((τ ∘ χ) k) :=
        (hδ'.eventually (eventually_gt_nhds (half_lt_self hd))).mono fun _ hk ↦ hk.le
      exact (bad_zero he hLL (NIG2Regular.bounded_radius_exploding_shape_vanishes x hij
        (half_pos hd) hM (hsub.eventually hQ) hδb hα hpp)).elim
  · have hβb : ∀ᶠ k in atTop, b ((τ ∘ χ) k) ∈ Icc (-(a₀+1)) (a₀+1) := by
      filter_upwards [hpp,hα.eventually (eventually_lt_nhds (lt_add_one a₀))] with k hk ha
      exact abs_le.mp (hk.2.le.trans ha.le)
    obtain ⟨ω,hω,b₀,_,hβ⟩ := subseq_bounded hβb
    apply classified_of_subseq hω
    have hωt := hω.tendsto_atTop
    rcases eq_or_lt_of_le hd₀.1 with hd | hd
    · rw [← hd] at hδ'
      exact half_mass_classified x i.isLt.pos he (hωt.eventually hpp) (hωt.eventually hLL)
        (hα.comp hωt) hβ (hδ'.comp hωt) (hμ'.comp hωt)
    · exact bounded_shape_classified x he (hωt.eventually hpp) (hωt.eventually hLL)
        (escaping_subseq hesc hω) (hα.comp hωt) hβ (hδ'.comp hωt) (hμ'.comp hωt) hd

private theorem classify_escape {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    classified x u := by
  let Q k := q (u k).2.2.1 (u k).2.2.2
  have hnon : 0 ≤ᶠ[atTop] Q := Eventually.of_forall fun _ ↦ sqrt_nonneg _
  obtain ⟨φ,hφ,hQ | ⟨Q₀,hQ₀,hQ⟩⟩ := subseq_nonnegative Q hnon
  all_goals
    apply classified_of_subseq hφ
    have hf := hφ.tendsto_atTop
    have hpp := hf.eventually hp
    have hLL := hf.eventually hL
  · exact normal_classified x hij he hpp hLL hQ
  · exact bounded_radius_classified x hij he (show 0 < Q₀+1 by positivity) hpp hLL
      (escaping_subseq hescape hφ)
      ((hQ.eventually (eventually_lt_nhds (lt_add_one Q₀))).mono fun _ hk ↦ hk.le)

private theorem excess_subseq {n : ℕ} {x : Fin n → ℝ} {u : ℕ → Param}
    (h : ExcessTrace x u) {φ : ℕ → ℕ} (hφ : StrictMono φ) :
    ExcessTrace x (u ∘ φ) := by
  have hf := hφ.tendsto_atTop
  cases h with
  | boundedShape z a b hm ha hb hα hβ hδ hμ hL =>
    exact .boundedShape z a b hm ha hb (hα.comp hf) (hβ.comp hf) (hδ.comp hf) (hμ.comp hf) (hL.comp hf)
  | largeShape z hm hα hδ hμ hh hW =>
    obtain ⟨ε,he,hW⟩ := hW
    exact .largeShape z hm (hα.comp hf) (hδ.comp hf) (hμ.comp hf) (hh.comp hf)
      ⟨ε,he,hf.eventually hW⟩

/-- Exhaustive competitive escaping subsequences on nonconstant samples.
Supercritical collapses carry the exact rescaled likelihood or path test,
and have a possibly infinite joint likelihood limit. -/
theorem detailed_competitive_escape_subsequence {n : ℕ} (x : Fin n → ℝ) {i j : Fin n}
    (hij : x i < x j) {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ DetailedTrace x (u ∘ φ) L) ∨
        ∃ L : EReal, (ε : EReal) ≤ L ∧
          Tendsto (fun k ↦ (joint x (u (φ k)) : EReal)) atTop (𝓝 L) ∧ ExcessTrace x (u ∘ φ)) := by
  obtain ⟨φ,hφ,h | h⟩ := classify_escape x hij he hp hL hescape
  · exact ⟨φ,hφ,Or.inl h⟩
  · obtain ⟨L,ψ,hψ,hlim⟩ := CompactSpace.tendsto_subseq (fun k ↦ (joint x (u (φ k)) : EReal))
    have hf := (hφ.comp hψ).tendsto_atTop
    have hbound := (hf.eventually hL).mono fun k hk ↦ (show (ε : EReal) ≤
      (joint x (u ((φ ∘ ψ) k)) : EReal) by exact_mod_cast hk)
    exact ⟨φ ∘ ψ,hφ.comp hψ,Or.inr ⟨L,ge_of_tendsto hlim hbound,hlim,excess_subseq h hψ⟩⟩

/-- Unboundedness, competitive subsequences, reachable envelopes, and
strict inward improvement of the losing faces for the all-free model.

The finite trace contains the regular chart coordinates and the
exact third-contact products. -/
theorem failure_classification {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (¬ BddAbove (joint x '' feasible) ↔
      (∃ z, ∀ i, x i = z) ∨
      (∃ z, extreme x z ∧ n < 3*multiplicity x z) ∨
      (∃ z, ¬ extreme x z ∧ n < 2*multiplicity x z)) ∧
    (∀ i j : Fin n, x i < x j →
      ∀ (u : ℕ → Param) (ε : ℝ), 0 < ε →
        (∀ᶠ k in atTop, u k ∈ feasible) →
        (∀ᶠ k in atTop, ε ≤ joint x (u k)) → escaping u →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ L > 0, Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ DetailedTrace x (u ∘ φ) L) ∨
            ∃ L : EReal, (ε : EReal) ≤ L ∧
              Tendsto (fun k ↦ (joint x (u (φ k)) : EReal)) atTop (𝓝 L) ∧
              ExcessTrace x (u ∘ φ))) ∧
    (∀ v, FaceValue x v → v ∈ boundaryValues (joint x) feasible) ∧
    (∀ a b d z : ℝ, 0 ≤ a → |b| = a → 0 < d →
      ∃ p ∈ feasible, likelihood x a b d z < joint x p) ∧
    (∀ s h z : ℝ, (s = 1 ∨ s = -1) → 0 < h →
      ∃ p ∈ feasible, (∏ i, NIGFaces.igDensity h 0 (s*(x i-z))) < joint x p) := by
  refine ⟨?_, fun _ _ hij _ _ he hp hL hx ↦
    detailed_competitive_escape_subsequence x hij he hp hL hx, fun _ hv ↦ face_reachable x hv,
    fun _ _ _ _ ha hb hd ↦ bounded_shape_excluded x hn ha hb hd,
    fun _ _ _ hs hh ↦ levy_excluded x hn hs hh⟩
  rw [nonempty_bounded_iff_massSafe x hn, massSafe_iff_extreme_and_interior x]
  rw [not_and_or]
  push Not
  constructor
  · intro h
    exact Or.inr h
  · rintro (⟨z,hz⟩ | h)
    · classical
      have hc : multiplicity x z = n := by simp [NIGCollapse.multiplicity, hz]
      exact Or.inl ⟨z, Or.inl (fun i ↦ (hz i).ge), by omega⟩
    · exact h

end
end UnivariateML.NIG3Failure
end
