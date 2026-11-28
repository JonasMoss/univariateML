module

public import UnivariateML.Family.Student2Skew

import Mathlib.Tactic
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Topology.Sequences

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Sequence-wise skew-Student boundary classification on the fitted chart.
The held df may be any positive real. A collapse over a subcritical
location has no positive limit. At an atom whose fitted floor gives an
infinite envelope, the classification records the infinite envelope.
At finite-envelope critical atoms it records the actual displacement,
df-rate and slant layers. -/

@[expose] public section

namespace UnivariateML.J4Student

open Set Filter Topology Real Student2Skew StudentSkew

noncomputable section

abbrev Chart := ℝ × ℝ × ℝ × ℝ

private noncomputable def value {n : ℕ} (x : Fin n → ℝ) (p : Chart) : ℝ :=
  StudentSkew.likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1

/-- A sequence escapes the domain if no subsequence converges to a point of it. -/
def Escapes (D : Set Chart) (p : ℕ → Chart) : Prop :=
  ∀ a ∈ D, ∀ φ : ℕ → ℕ, StrictMono φ → ¬ Tendsto (p ∘ φ) atTop (𝓝 a)

/-- The common contact argument, including for moving location and df. -/
def contact (b : ℝ) (p : Chart) : ℝ :=
  p.2.2.2 * (b-p.1) * sqrt ((p.2.2.1+1)/(p.2.2.1*p.2.1^2+(b-p.1)^2))

/-- The oriented product of the off-contact and contact multipliers. -/
def orientedFactor {n : ℕ} (x : Fin n → ℝ) (b ε : ℝ) (F : ℝ → ℝ) (t : EReal) : ℝ :=
  ∏ i, if 0 < ε*(x i-b) then 2 else if x i = b then EReal.rec 0 F 2 t else 0

/-- Actual positive subsequential limits, with the corresponding shape,
scale, location and slant limits recorded alongside each height. -/
def PositiveExit {n : ℕ} (x : Fin n → ℝ) (μ ν ω slant : Option ℝ)
    (p : ℕ → Chart) (B : ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    let m := fun j ↦ (p (φ j)).1
    let a := fun j ↦ (p (φ j)).2.1
    let v := fun j ↦ (p (φ j)).2.2.1
    let α := fun j ↦ (p (φ j)).2.2.2
    ∃ b ∈ locations μ, Tendsto m atTop (𝓝 b) ∧
      ((∃ s ∈ scales ω, 0 < s ∧ Tendsto a atTop (𝓝 s) ∧
        ((ν = none ∧ Tendsto v atTop atTop ∧ ∃ β ∈ locations slant,
          Tendsto α atTop (𝓝 β) ∧ B = skewNormalHeight x b s β) ∨
         (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧ Tendsto (fun j ↦ ε * α j) atTop atTop ∧
          ∃ t : EReal, (μ = none ∨ t = 0) ∧
            Tendsto (fun j ↦ (contact b (p (φ j)) : EReal)) atTop (𝓝 t) ∧
            ((∃ q ∈ shapes ν, Tendsto v atTop (𝓝 q) ∧
              B = TDist.likelihood x b q s * orientedFactor x b ε
                (fun u ↦ 2 * studentCDF (q+1) u) t) ∨
             (ν = none ∧ Tendsto v atTop atTop ∧
              B = (∏ i, TDist.normalDensity b s (x i)) *
                orientedFactor x b ε (fun u ↦ 2 * SkewLSGaussian.Φ u) t))))) ∨
       (ω = none ∧ Tendsto a atTop (𝓝[>] 0) ∧ (∃ i, x i = b) ∧
        ((ν = none ∧ Tendsto v atTop atTop ∧ ∀ i, x i = b) ∨
         (∃ q ∈ shapes ν, Tendsto v atTop (𝓝 q) ∧ TDist.exponent x b q ≤ 0 ∧
          (TDist.exponent x b (ν.getD 1) < 0 ∨
           (q = ν.getD 1 ∧ TDist.exponent x b q = 0 ∧
            ∃ d ρ : ℝ, (μ = none ∨ d = 0) ∧ ρ ≤ 0 ∧
              Tendsto (fun j ↦ (m j-b)/a j) atTop (𝓝 d) ∧
              Tendsto (fun j ↦ (v j-q)*log (a j)) atTop (𝓝 ρ) ∧
              ((∃ β ∈ locations slant, Tendsto α atTop (𝓝 β) ∧
                B = criticalBase x b q d ρ * atomSlantFactor x b q β d) ∨
               (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧
                Tendsto (fun j ↦ ε * α j) atTop atTop ∧
                ∃ t : EReal, (μ = none ∨ t = 0) ∧
                  Tendsto (fun j ↦ (contact b (p (φ j)) : EReal)) atTop (𝓝 t) ∧
                  B = criticalBase x b q d ρ *
                    orientedFactor x b ε (fun u ↦ 2 * studentCDF (q+1) u) t))))))))

private theorem locations_closed (μ : Option ℝ) : IsClosed (locations μ) := by
  cases μ
  · exact isClosed_univ
  · exact isClosed_singleton

private theorem shapes_closed (ν : Option ℝ) : IsClosed (shapes ν) := by
  cases ν
  · exact isClosed_Ici
  · exact isClosed_singleton

private theorem scales_closed (ω : Option ℝ) : IsClosed (scales ω) := by
  cases ω
  · exact isClosed_univ
  · exact isClosed_singleton

private theorem shape_floor (ν : Option ℝ) {v : ℝ} (h : v ∈ shapes ν) : ν.getD 1 ≤ v := by
  cases ν with
  | none => exact h
  | some q =>
    have he : v = q := h
    exact le_of_eq he.symm

private theorem contact_held {p : ℕ → Chart} {μ : Option ℝ}
    (hp : ∀ j, (p j).1 ∈ locations μ) {b : ℝ} (hb : b ∈ locations μ)
    {t : EReal} (ht : Tendsto (fun j ↦ (contact b (p j) : EReal)) atTop (𝓝 t)) :
    μ = none ∨ t = 0 := by
  cases μ with
  | none => exact Or.inl rfl
  | some m =>
    have hb' : b = m := hb
    have hm j : (p j).1 = m := hp j
    exact Or.inr (tendsto_nhds_unique ht (tendsto_const_nhds.congr fun j ↦ by
      simp [contact, hb', hm j]))

private theorem dominated {n : ℕ} (x : Fin n → ℝ) (b ν α a : ℝ) :
    0 ≤ StudentSkew.likelihood x b ν α a ∧
      StudentSkew.likelihood x b ν α a ≤ (2 : ℝ)^n * TDist.likelihood x b ν a := by
  unfold StudentSkew.likelihood
  constructor
  · exact mul_nonneg (exp_pos _).le
      (Finset.prod_nonneg fun _ _ ↦ mul_nonneg zero_le_two (cdf_bounds _ _).1)
  · rw [mul_comm ((2 : ℝ)^n)]
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    rw [show (2 : ℝ)^n = ∏ _ : Fin n, (2 : ℝ) by simp]
    exact Finset.prod_le_prod₀ (fun _ _ ↦ mul_nonneg zero_le_two (cdf_bounds _ _).1)
      (fun _ _ ↦ mul_le_of_le_one_right zero_le_two (cdf_bounds _ _).2)

private theorem vanish_under_base {n : ℕ} (x : Fin n → ℝ)
    {ι : Type*} {l : Filter ι} {m a v α : ι → ℝ}
    (h : Tendsto (fun j ↦ TDist.likelihood x (m j) (v j) (a j)) l (𝓝 0)) :
    Tendsto (fun j ↦ likelihood x (m j) (v j) (α j) (a j)) l (𝓝 0) := by
  have H := h.const_mul ((2 : ℝ)^n)
  rw [mul_zero] at H
  exact squeeze_zero' (Eventually.of_forall fun j ↦ (dominated x (m j) (v j) (α j) (a j)).1)
    (Eventually.of_forall fun j ↦ (dominated x (m j) (v j) (α j) (a j)).2) H

private theorem atom_of_nonpos {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {b q : ℝ}
    (hq : 0 < q) (he : TDist.exponent x b q ≤ 0) : ∃ i, x i = b := by
  by_contra! h
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  exact (mul_pos hq hn').not_ge (by simpa [TDist.exponent, TDist.multiplicity, h] using he)

private theorem critical_floor {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {b q f : ℝ} (hf : 0 < f) (hq : f ≤ q) (he : TDist.exponent x b q ≤ 0)
    (hE : 0 ≤ TDist.exponent x b f) : q = f ∧ TDist.exponent x b q = 0 := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hk : 0 < ((n : ℝ)-TDist.multiplicity x b) := by
    by_contra! h
    have hm := mul_nonpos_of_nonneg_of_nonpos hf.le h
    unfold TDist.exponent at hE
    linarith
  have heq : q = f := by
    by_contra h
    have hprod := mul_pos (sub_pos.mpr (hq.lt_of_ne (Ne.symm h))) hk
    unfold TDist.exponent at he hE
    nlinarith only [hprod, he, hE]
  exact ⟨heq, he.antisymm (heq.symm ▸ hE)⟩

private theorem shape_limit {v : ℕ → ℝ} {ν : Option ℝ} {z : EReal}
    (h : Tendsto (fun j ↦ (v j : EReal)) atTop (𝓝 z)) (hv : ∀ j, v j ∈ shapes ν) :
    (∃ q ∈ shapes ν, Tendsto v atTop (𝓝 q)) ∨ (ν = none ∧ Tendsto v atTop atTop) := by
  cases z using EReal.rec with
  | bot =>
    obtain ⟨j,hj⟩ :=
      ((EReal.tendsto_coe_nhds_bot_iff.mp h).eventually_lt_atBot (ν.getD 1)).exists
    exact (hj.not_ge (shape_floor ν (hv j))).elim
  | coe q =>
    have ht := EReal.tendsto_coe.mp h
    exact Or.inl ⟨q, (shapes_closed ν).mem_of_tendsto ht (Eventually.of_forall hv), ht⟩
  | top =>
    have ht := EReal.tendsto_coe_nhds_top_iff.mp h
    cases ν with
    | none => exact Or.inr ⟨rfl, ht⟩
    | some q =>
      obtain ⟨j,hj⟩ := (ht.eventually_gt_atTop q).exists
      exact (hj.ne (show v j = q from hv j).symm).elim

private theorem slant_limit {α : ℕ → ℝ} {slant : Option ℝ} {z : EReal}
    (h : Tendsto (fun j ↦ (α j : EReal)) atTop (𝓝 z))
    (hα : ∀ j, α j ∈ locations slant) :
    (∃ β ∈ locations slant, Tendsto α atTop (𝓝 β)) ∨
      (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧ Tendsto (fun j ↦ ε*α j) atTop atTop) := by
  cases z using EReal.rec with
  | bot =>
    have ht := EReal.tendsto_coe_nhds_bot_iff.mp h
    cases slant with
    | none =>
      exact Or.inr ⟨rfl, -1, by norm_num, by
        simpa only [neg_one_mul, Function.comp_def] using tendsto_neg_atBot_atTop.comp ht⟩
    | some β =>
      obtain ⟨j,hj⟩ := (ht.eventually_lt_atBot β).exists
      exact (hj.ne (show α j = β from hα j)).elim
  | top =>
    have ht := EReal.tendsto_coe_nhds_top_iff.mp h
    cases slant with
    | none => exact Or.inr ⟨rfl, 1, by norm_num, by simpa using ht⟩
    | some β =>
      obtain ⟨j,hj⟩ := (ht.eventually_gt_atTop β).exists
      exact (hj.ne (show α j = β from hα j).symm).elim
  | coe β =>
    have ht := EReal.tendsto_coe.mp h
    exact Or.inl ⟨β, (locations_closed slant).mem_of_tendsto ht (Eventually.of_forall hα), ht⟩

private theorem critical_coordinates {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {b q B : ℝ} (hq : 0 < q) (he : TDist.exponent x b q = 0) (hB : 0 < B)
    {m a v α : ℕ → ℝ} (hm : Tendsto m atTop (𝓝 b))
    (ha : Tendsto a atTop (𝓝[>] 0)) (hv : Tendsto v atTop (𝓝 q)) (hvge : ∀ j, q ≤ v j)
    (hL : Tendsto (fun j ↦ StudentSkew.likelihood x (m j) (v j) (α j) (a j)) atTop (𝓝 B)) :
    ∃ ψ : ℕ → ℕ, StrictMono ψ ∧ ∃ d ρ : ℝ, ρ ≤ 0 ∧
      Tendsto (fun j ↦ (m (ψ j)-b)/a (ψ j)) atTop (𝓝 d) ∧
      Tendsto (fun j ↦ (v (ψ j)-q)*log (a (ψ j))) atTop (𝓝 ρ) := by
  let δ := fun j ↦ (m j-b)/a j
  let ρ := fun j ↦ (v j-q)*log (a j)
  let p : ℕ → EReal × EReal := fun j ↦ (δ j,ρ j)
  obtain ⟨w,ψ,hψ,hw⟩ := CompactSpace.tendsto_subseq p
  have ht := hψ.tendsto_atTop
  have hd : Tendsto (fun j ↦ (δ (ψ j) : EReal)) atTop (𝓝 w.1) := (continuous_fst.tendsto w).comp hw
  have hr : Tendsto (fun j ↦ (ρ (ψ j) : EReal)) atTop (𝓝 w.2) := (continuous_snd.tendsto w).comp hw
  have H := Student2MovingCollapse.moving_critical_atom_base x hn b hq he
    (hm.comp ht) (ha.comp ht) (hv.comp ht)
  have hZero (h : Tendsto (fun j ↦ TDist.likelihood x (m (ψ j)) (v (ψ j)) (a (ψ j))) atTop (𝓝 0)) :
      False := hB.ne' (tendsto_nhds_unique (hL.comp ht) (vanish_under_base (α := α ∘ ψ) x h))
  have hρ : ∀ᶠ j in atTop, ρ (ψ j) ≤ 0 := ht.eventually (by
    filter_upwards [(tendsto_log_nhdsGT_zero.comp ha).eventually_lt_atBot 0] with j hj
    exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr (hvge j)) hj.le)
  generalize w.1 = wd at hd
  generalize w.2 = wr at hr
  cases wd using EReal.rec with
  | bot =>
    have hd' := (tendsto_neg_atBot_atTop.comp (EReal.tendsto_coe_nhds_bot_iff.mp hd)).atTop_pow₀
      (by norm_num : (2 : ℕ) ≠ 0)
    exact (hZero (H.2.2 (Eventually.of_forall fun j ↦ hvge (ψ j))
      (by simpa [Function.comp_def, δ] using hd'))).elim
  | top =>
    exact (hZero (H.2.2 (Eventually.of_forall fun j ↦ hvge (ψ j))
      ((EReal.tendsto_coe_nhds_top_iff.mp hd).atTop_pow₀ (by norm_num)))).elim
  | coe d =>
    have hd' := EReal.tendsto_coe.mp hd
    cases wr using EReal.rec with
    | bot => exact (hZero (H.2.1 (EReal.tendsto_coe_nhds_bot_iff.mp hr))).elim
    | top =>
      have hrate := (EReal.tendsto_coe_nhds_top_iff.mp hr).eventually_gt_atTop 0
      obtain ⟨j,hj,hj'⟩ := (hrate.and hρ).exists
      exact (hj.not_ge hj').elim
    | coe r =>
      have hr' := EReal.tendsto_coe.mp hr
      exact ⟨ψ,hψ,d,r,le_of_tendsto hr' hρ,hd',hr'⟩

set_option maxHeartbeats 2500000 in
-- Elaborating the four extended-real coordinates and all contact branches requires a larger budget.
private theorem classify {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (μ ν ω slant : Option ℝ) (hq₀ : 0 < ν.getD 1) (hs₀ : 0 < ω.getD 1)
    {p : ℕ → Chart} {B : ℝ} (hB : 0 < B)
    (hp : ∀ j, p j ∈ freeSlantDomain μ ν ω ∧ (p j).2.2.2 ∈ locations slant)
    (hL : Tendsto (value x ∘ p) atTop (𝓝 B))
    (hescape : Escapes {q ∈ freeSlantDomain μ ν ω | q.2.2.2 ∈ locations slant} p) :
    PositiveExit x μ ν ω slant p B := by
  let u : ℕ → EReal × EReal × EReal × EReal := fun j ↦
    ((p j).1,(p j).2.1,(p j).2.2.1,(p j).2.2.2)
  obtain ⟨z,φ,hφ,hu⟩ := CompactSpace.tendsto_subseq u
  let m := fun j ↦ (p (φ j)).1
  let a := fun j ↦ (p (φ j)).2.1
  let v := fun j ↦ (p (φ j)).2.2.1
  let α := fun j ↦ (p (φ j)).2.2.2
  have hm : Tendsto (fun j ↦ (m j : EReal)) atTop (𝓝 z.1) :=
    (continuous_fst.tendsto z).comp hu
  have ha : Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hu
  have hv : Tendsto (fun j ↦ (v j : EReal)) atTop (𝓝 z.2.2.1) :=
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto z).comp hu
  have hα : Tendsto (fun j ↦ (α j : EReal)) atTop (𝓝 z.2.2.2) :=
    ((continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto z).comp hu
  have hmOK (j : ℕ) : m j ∈ locations μ := (hp (φ j)).1.1
  have haOK (j : ℕ) : a j ∈ scales ω := (hp (φ j)).1.2.2.1
  have hvOK (j : ℕ) : v j ∈ shapes ν := (hp (φ j)).1.2.2.2
  have hαOK (j : ℕ) : α j ∈ locations slant := (hp (φ j)).2
  have ha₀ : ∀ᶠ j in atTop, 0 < a j := Eventually.of_forall fun j ↦ (hp (φ j)).1.2.1
  have hV : Tendsto (fun j ↦ StudentSkew.likelihood x (m j) (v j) (α j) (a j))
      atTop (𝓝 B) := hL.comp hφ.tendsto_atTop
  have hZero (h : Tendsto (fun j ↦ TDist.likelihood x (m j) (v j) (a j)) atTop (𝓝 0)) :
      False := hB.ne' (tendsto_nhds_unique hV (vanish_under_base (α := α) x h))
  have hRemote (h : Tendsto a atTop atTop ∨ Tendsto m atTop (cocompact ℝ)) : False := by
    apply hZero
    cases ν with
    | none =>
      exact Student2Normal.moving_shape_remote_ends x hn ha₀
        (Eventually.of_forall fun j ↦ shape_floor none (hvOK j)) h
    | some q =>
      have hvq (j : ℕ) : v j = q := hvOK j
      refine (StudentFaces.lst_fixed_df_remote_ends x hn (show 0 < q from hq₀) ha₀ h).congr ?_
      intro j
      simp [hvq]
  have hν := shape_limit hv hvOK
  have hA := slant_limit hα hαOK
  generalize z.1 = zm at hm
  generalize z.2.1 = za at ha
  cases zm using EReal.rec with
  | bot =>
    exact (hRemote (.inr ((EReal.tendsto_coe_nhds_bot_iff.mp hm).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left)))).elim
  | top =>
    exact (hRemote (.inr ((EReal.tendsto_coe_nhds_top_iff.mp hm).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right)))).elim
  | coe b =>
    have hm' := EReal.tendsto_coe.mp hm
    have hb := (locations_closed μ).mem_of_tendsto hm' (Eventually.of_forall hmOK)
    cases za using EReal.rec with
    | bot =>
      have hneg := (EReal.tendsto_coe_nhds_bot_iff.mp ha).eventually_lt_atBot 0
      obtain ⟨j,hj,hj'⟩ := (hneg.and ha₀).exists
      exact (hj.not_ge hj'.le).elim
    | top => exact (hRemote (.inl (EReal.tendsto_coe_nhds_top_iff.mp ha))).elim
    | coe s =>
      have hs := EReal.tendsto_coe.mp ha
      have hs' := ge_of_tendsto hs (ha₀.mono fun _ hj ↦ hj.le)
      have hsOK := (scales_closed ω).mem_of_tendsto hs (Eventually.of_forall haOK)
      rcases hs'.eq_or_lt with hzero | hspos
      · subst s
        have hf : ω = none := by
          cases ω with
          | none => rfl
          | some σ =>
            have heq : (0 : ℝ) = σ := hsOK
            exact ((show 0 < σ from hs₀).ne' heq.symm).elim
        have hscale : Tendsto a atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hs,ha₀⟩
        rcases hν with ⟨q,hq,hvq⟩ | ⟨hν,hvq⟩
        · have hq' := hq₀.trans_le (shape_floor ν hq)
          have he : TDist.exponent x b q ≤ 0 := le_of_not_gt fun hh ↦
            hZero ((Student2MovingCollapse.moving_shape_collapse x b hq' hm' hscale hvq).1 hh)
          have hatom := atom_of_nonpos hn x hq' he
          by_cases heFloor : TDist.exponent x b (ν.getD 1) < 0
          · exact ⟨φ,hφ,b,hb,hm',Or.inr ⟨hf,hscale,hatom,Or.inr ⟨q,hq,hvq,he,Or.inl heFloor⟩⟩⟩
          obtain ⟨hqf, hcrit⟩ :=
            critical_floor hn x hq₀ (shape_floor ν hq) he (le_of_not_gt heFloor)
          have hvge j : q ≤ v j := hqf.symm ▸ shape_floor ν (hvOK j)
          obtain ⟨ψ,hψ,d,ρ,hρ,hd,hr⟩ :=
            critical_coordinates x hn hq' hcrit hB hm' hscale hvq hvge hV
          have hd0 : μ = none ∨ d = 0 := by
            cases μ with
            | none => exact Or.inl rfl
            | some c =>
              have hbc : b = c := hb
              have hmc j : m j = c := hmOK j
              exact Or.inr (tendsto_nhds_unique hd (by simp [hbc,hmc]))
          have finish (χ : ℕ → ℕ) (hχ : StrictMono χ) :
              let τ := φ ∘ ψ ∘ χ
              (∃ β ∈ locations slant, Tendsto (fun j ↦ (p (τ j)).2.2.2) atTop (𝓝 β) ∧
                B = criticalBase x b q d ρ * atomSlantFactor x b q β d) ∨
              (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧
                Tendsto (fun j ↦ ε * (p (τ j)).2.2.2) atTop atTop ∧
                ∃ t : EReal, (μ = none ∨ t = 0) ∧
                  Tendsto (fun j ↦ (contact b (p (τ j)) : EReal)) atTop (𝓝 t) ∧
                  B = criticalBase x b q d ρ *
                    orientedFactor x b ε (fun u ↦ 2 * studentCDF (q+1) u) t) →
              PositiveExit x μ ν ω slant p B := by
            intro τ H
            have hψχ := (hψ.comp hχ).tendsto_atTop
            exact ⟨τ,hφ.comp (hψ.comp hχ),b,hb,hm'.comp hψχ,
              Or.inr ⟨hf,hscale.comp hψχ,hatom,Or.inr ⟨q,hq,hvq.comp hψχ,he,Or.inr
                ⟨hqf,hcrit,d,ρ,hd0,hρ,hd.comp hχ.tendsto_atTop,hr.comp hχ.tendsto_atTop,H⟩⟩⟩⟩
          rcases hA with ⟨β,hβ,hαβ⟩ | ⟨hfree,ε,hε,hαε⟩
          · have ht := hψ.tendsto_atTop
            have H := (moving_critical_skew_faces x hn hq' hcrit (hm'.comp ht)
              (hscale.comp ht) (hvq.comp ht) hd hr).1 β (hαβ.comp ht)
            apply finish id strictMono_id
            exact Or.inl ⟨β,hβ,hαβ.comp ht,tendsto_nhds_unique (hV.comp ht) H⟩
          · obtain ⟨t,χ,hχ,hz⟩ := CompactSpace.tendsto_subseq
              (fun j ↦ (contact b (p (φ (ψ j))) : EReal))
            have ht := (hψ.comp hχ).tendsto_atTop
            have H := (moving_critical_skew_faces x hn hq' hcrit (hm'.comp ht)
              (hscale.comp ht) (hvq.comp ht) (hd.comp hχ.tendsto_atTop)
              (hr.comp hχ.tendsto_atTop)).2 ε hε (hαε.comp ht) t hz
            exact finish χ hχ (Or.inr ⟨hfree,ε,hε,hαε.comp ht,t,
              contact_held (fun j ↦ hmOK (ψ (χ j))) hb hz,hz,
              tendsto_nhds_unique (hV.comp ht) H⟩)
        · have hall : ∀ i, x i = b := by
            by_contra! h
            exact hZero (Student2Normal.zero_scale_normal_corner x hm' hscale hvq h)
          exact ⟨φ,hφ,b,hb,hm',Or.inr ⟨hf,hscale,⟨⟨0,hn⟩,hall _⟩,Or.inl ⟨hν,hvq,hall⟩⟩⟩
      · rcases hA with ⟨β,hβ,hαβ⟩ | ⟨hfree,ε,hε,hαε⟩
        · rcases hν with ⟨q,hq,hvq⟩ | ⟨hν,hvq⟩
          · exact (hescape (b,s,q,β) ⟨⟨hb,hspos,hsOK,hq⟩,hβ⟩ φ hφ
              (hm'.prodMk_nhds (hs.prodMk_nhds (hvq.prodMk_nhds hαβ)))).elim
          · exact ⟨φ,hφ,b,hb,hm',Or.inl ⟨s,hsOK,hspos,hs,Or.inl
              ⟨hν, hvq, β, hβ, hαβ,
                tendsto_nhds_unique hV (moving_skew_normal_face x hspos hm' hs hvq hαβ)⟩⟩⟩
        · obtain ⟨t,ψ,hψ,hz⟩ := CompactSpace.tendsto_subseq
            (fun j ↦ (contact b (p (φ j)) : EReal))
          have ht := hψ.tendsto_atTop
          have H := moving_oriented_faces x hspos (hm'.comp ht) (hs.comp ht) hε (hαε.comp ht) hz
          refine ⟨φ ∘ ψ,hφ.comp hψ,b,hb,hm'.comp ht,Or.inl
            ⟨s,hsOK,hspos,hs.comp ht,Or.inr ⟨hfree,ε,hε,hαε.comp ht,t,
              contact_held (fun j ↦ hmOK (ψ j)) hb hz,hz,?_⟩⟩⟩
          rcases hν with ⟨q,hq,hvq⟩ | ⟨hν,hvq⟩
          · exact Or.inl ⟨q,hq,hvq.comp ht,tendsto_nhds_unique (hV.comp ht)
              (H.1 q (hq₀.trans_le (shape_floor ν hq)) (hvq.comp ht))⟩
          · exact Or.inr ⟨hν,hvq.comp ht,tendsto_nhds_unique (hV.comp ht) (H.2 (hvq.comp ht))⟩

/-- Atlas st / all free / failure.
Majority-atom divergence and each positive boundary trace on the fitted branch. -/
theorem all_free {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (let D : Set (ℝ × ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let B := sSup (fittedFaces x)
    ((¬ BddAbove (L '' D)) ↔ ∃ b, n < 2 * TDist.multiplicity x b) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 2 * TDist.multiplicity x b ≤ n) ∧ ∃ p ∈ D,
      ((1 < p.2.2.1 ∧ fderiv ℝ (fun q ↦ log (L q)) p = 0) ∨
        (p.2.2.1 = 1 ∧ ∀ b a β, 0 < a → likelihood x b 1 β a ≤ L p)) ∧ B ≤ L p) ∧
    ((∀ b, 2 * TDist.multiplicity x b ≤ n) →
      IsLUB (fittedFaces x) B ∧ (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none none none) p →
      PositiveExit x none none none none p B) := by
  refine ⟨fitted_all_free_decision x hn , ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn none none none none zero_lt_one zero_lt_one hB
    (fun j ↦ ⟨hp j, mem_univ _⟩) hL
    (fun q hq φ hφ ↦ hesc q hq.1 φ hφ)

/-- Atlas st / alpha / failure.
The only positive exits are fixed-slant normal and atom-collapse layers. -/
theorem held_alpha {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β : ℝ) :
    (let D := fixedSlantDomain none none
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b 1
    let F := fixedSlantFaces x β none none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, fixedSlantCandidate x β none none p ∧ B ≤ L p) ∧
    ((∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({q ∈ freeSlantDomain none none none | q.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x none none none (some β) p B) := by
  refine ⟨held_alpha_decision x hn β, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn none none none (some β) zero_lt_one zero_lt_one hB hp hL
    hesc

/-- Atlas st / alpha+nu / failure.
Only scale collapse at an atom can give a positive exit. -/
theorem held_alpha_df {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β : ℝ) {q : ℝ} (hq : 0 < q) :
    (let D := fixedSlantDomain none (some q)
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b q
    let F := fixedSlantFaces x β none (some q)
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, fixedSlantCandidate x β none (some q) p ∧ B ≤ L p) ∧
    ((∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none (some q) none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({u ∈ freeSlantDomain none (some q) none | u.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x none (some q) none (some β) p B) := by
  refine ⟨held_alpha_df_decision x hn β hq, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn none (some q) none (some β) hq zero_lt_one hB hp hL
    hesc

/-- Atlas st / alpha+xi / failure.
The same-hold normal trace and held-location collapse exhaust positive exits. -/
theorem held_alpha_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β b : ℝ) :
    (let D := fixedSlantDomain (some b) none
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b 1
    let F := fixedSlantFaces x β (some b) none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ y ∈ locations (some b), E y < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ y ∈ locations (some b), 0 ≤ E y) ∧
      ∃ p ∈ D, fixedSlantCandidate x β (some b) none p ∧ B ≤ L p) ∧
    ((∀ y ∈ locations (some b), 0 ≤ E y) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain (some b) none none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({q ∈ freeSlantDomain (some b) none none | q.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x (some b) none none (some β) p B) := by
  refine ⟨held_alpha_location_decision x hn β b, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn (some b) none none (some β) zero_lt_one zero_lt_one hB hp hL
    hesc

/-- Atlas st / nu / failure.
The oriented same-df half-Student and atom-collapse branches exhaust positive exits. -/
theorem held_df {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 0 < q) :
    (let D := freeSlantDomain none (some q) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E := fun b ↦ TDist.exponent x b q
    let F := freeSlantFaces x none (some q) none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ (none : Option ℝ) = none ∧ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ ((none : Option ℝ) = none → ∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, freeSlantCandidate x none (some q) none p ∧ B ≤ L p) ∧
    (((none : Option ℝ) = none → ∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none (some q) none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none (some q) none) p →
      PositiveExit x none (some q) none none p B) := by
  refine ⟨held_df_decision x hn hq, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn none (some q) none none hq zero_lt_one hB (fun j ↦ ⟨hp j, mem_univ _⟩) hL
    (fun q hq φ hφ ↦ hesc q hq.1 φ hφ)

/-- Atlas st / nu+xi / failure.
The critical and divergent decisions accompany the held-contact half-Student exits. -/
theorem held_df_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (b : ℝ) {q : ℝ} (hq : 0 < q) :
    (let D := freeSlantDomain (some b) (some q) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E := TDist.exponent x b q
    let mixed := (∃ i, b < x i) ∧ (∃ i, x i < b)
    let B := sSup (freeSlantFaces x (some b) (some q) none)
    ((∃ p ∈ D, IsMaxOn L D p) ↔ 0 < E ∧ mixed) ∧
    ((¬ BddAbove (L '' D)) ↔ E < 0) ∧
    (E = 0 ∨ (0 < E ∧ ¬ mixed) →
      IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
    (0 < E → ∃! a, 0 < a ∧ TDist.scaleScore x b q a = 0)) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain (some b) (some q) none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain (some b) (some q) none) p →
      PositiveExit x (some b) (some q) none none p B) := by
  refine ⟨held_df_location_decision x hn b hq, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn (some b) (some q) none none hq zero_lt_one hB (fun j ↦ ⟨hp j, mem_univ _⟩) hL
    (fun q hq φ hφ ↦ hesc q hq.1 φ hφ)

/-- Atlas st / omega / failure.
Only the same-scale skew-normal and oriented half-Student and half-normal traces survive. -/
theorem held_scale {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    (let D := freeSlantDomain none none (some s)
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let F := freeSlantFaces x none none (some s)
    let B := sSup F
    BddAbove (L '' D) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D, freeSlantCandidate x none none (some s) p ∧ B ≤ L p) ∧
    IsLUB F B ∧ (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B)) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none (some s)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none none (some s)) p →
      PositiveExit x none none (some s) none p B) := by
  refine ⟨held_scale_decision x hn hs, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn none none (some s) none zero_lt_one hs hB (fun j ↦ ⟨hp j, mem_univ _⟩) hL
    (fun q hq φ hφ ↦ hesc q hq.1 φ hφ)

/-- Atlas st / xi / failure.
All positive exits retain the held location, including its contact and atom layers. -/
theorem held_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    (let D := freeSlantDomain (some b) none none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E := TDist.exponent x b 1
    let F := freeSlantFaces x (some b) none none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ E < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ 0 ≤ E ∧
      ∃ p ∈ D, freeSlantCandidate x (some b) none none p ∧ B ≤ L p) ∧
    (0 ≤ E → IsLUB F B ∧ (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain (some b) none none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain (some b) none none) p →
      PositiveExit x (some b) none none none p B) := by
  refine ⟨held_location_decision x hn b, ?_⟩
  intro p B hB hp hL hesc
  exact classify x hn (some b) none none none zero_lt_one zero_lt_one hB (fun j ↦ ⟨hp j, mem_univ _⟩) hL
    (fun q hq φ hφ ↦ hesc q hq.1 φ hφ)

end
end UnivariateML.J4Student
end
