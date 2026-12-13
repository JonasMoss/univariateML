module

public import UnivariateML.Family.NIGHeldNormal
public import UnivariateML.Family.NIGHeldRate
public import UnivariateML.Family.NIGHeldThird
public import UnivariateML.Family.NIGHeldConstants

import Mathlib.Topology.Order.IsLUB
import Mathlib.Tactic

set_option linter.style.header false

/-!
# NIG existence at held location, with or without held tilt

The finite and limiting parameters use the same tilt constraint. We work
with ordinary likelihoods. At a critical extreme contact we take the supremum
over all positive shape-scale products, so no special-function maximizer is
needed. This is the envelope in the held-location comparison rule of the
2026-11-30 NIG report.
-/

@[expose] public section

namespace UnivariateML.NIGHeldCriterion

open Real Set Filter Finset
open scoped Topology BigOperators
open UnivariateML.NIG2Escape UnivariateML.NIG2Criterion UnivariateML.NIG3Criterion
open UnivariateML.NIG2SequentialCompactness UnivariateML.NIGCollapse UnivariateML.NIGExponent

noncomputable section

/-- A missing tilt constraint leaves the entire open cone available. -/
def allowed (B : Option ℝ) (b : ℝ) : Prop := B = none ∨ B = some b

def domain (z : ℝ) (B : Option ℝ) : Set Param :=
  {p | p ∈ feasible ∧ p.2.2.2 = z ∧ allowed B p.2.1}

variable {n : ℕ} (x : Fin n → ℝ) (z : ℝ) (B : Option ℝ)

def safe : Prop :=
  2 * multiplicity x z ≤ n ∧ (B = none → extreme x z → 3 * multiplicity x z ≤ n)

/-- Normal, positive-rate inverse Gaussian, and critical contact values.
The normal center is unrestricted when the tilt is free. -/
inductive Face : ℝ → Prop
  | normal (κ c : ℝ) (hk : 0 < κ) (hc : ∀ b, B = some b → c = z + b / κ) :
      Face (∏ i, √(κ / (2 * π)) * exp (-(κ * (x i - c) ^ 2 / 2)))
  | ig (s h t : ℝ) (hf : B = none) (hs : s = 1 ∨ s = -1) (hh : 0 < h) (ht : 0 < t) :
      Face (∏ i, NIGFaces.igDensity h t (s * (x i - z)))
  | half (a b : ℝ) (hm : n = 2 * multiplicity x z)
      (ha : 0 ≤ a) (hb : |b| ≤ a) (hc : allowed B b) : Face (halfValue x z a b)
  | third (a : ℝ) (hf : B = none) (he : extreme x z) (hm : n = 3 * multiplicity x z)
      (ha : 0 < a) : Face (NIGHeldThird.value x z a)

private theorem normal_exists : ∃ v > 0, Face x z B v := by
  refine ⟨_, ?_, .normal 1 (z + B.getD 0 / 1) one_pos ?_⟩
  · exact prod_pos fun _ _ ↦ by positivity
  · rintro b rfl
    rfl

/-- Upper bounds on feasible likelihoods cover every retained face, including
the endpoints of the half-mass cone. -/
theorem face_le {C v : ℝ} (hC : ∀ p ∈ domain z B, joint x p ≤ C)
    (hv : Face x z B v) : v ≤ C := by
  cases hv with
  | normal κ c hk hc =>
    cases B with
    | none =>
      obtain ⟨a,d,hp,hl⟩ := NIGHeldNormal.free_tilt_path x z c hk
      exact le_of_tendsto hl (Eventually.of_forall fun k ↦
        hC (a k,(c-z)*κ,d k,z) ⟨hp k,rfl,Or.inl rfl⟩)
    | some b =>
      rw [hc b rfl]
      obtain ⟨a,d,hp,hl⟩ := NIGHeldNormal.fixed_tilt_path x z b hk
      exact le_of_tendsto hl (Eventually.of_forall fun k ↦
        hC (a k,b,d k,z) ⟨hp k,rfl,Or.inr rfl⟩)
  | ig s h t hf hs hh ht =>
    have hl := tendsto_finsetProd (univ : Finset (Fin n)) fun i _ ↦
      (NIGFaces.ig_face_path hh ht (s * (x i - z))).2
    apply le_of_tendsto hl
    filter_upwards [(NIGFaces.ig_face_path hh ht 0).1] with a ha
    rcases hs with rfl | rfl
    · simpa only [joint, likelihood, one_mul] using hC (a,a-t,√(h/a),z) ⟨ha,rfl,Or.inl hf⟩
    · have hb : |-(a-t)| < a := by rw [abs_neg]; exact ha.2
      refine le_trans (le_of_eq ?_) (hC (a,-(a-t),√(h/a),z) ⟨⟨ha.1,hb⟩,rfl,Or.inl hf⟩)
      unfold joint likelihood
      apply prod_congr rfl
      intro i _
      simp only [neg_one_mul]
      rw [← density_reflect a (a-t) _ (-(x i-z)), neg_neg]
  | half a b hm ha hb hc =>
    have hd : Tendsto (fun r : ℝ ↦ r) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have hp : ∀ᶠ r : ℝ in 𝓝[>] 0, 0 < r ∧ |b| < a + r := by
      filter_upwards [self_mem_nhdsWithin] with r hr
      exact ⟨hr,hb.trans_lt (lt_add_of_pos_right _ hr)⟩
    have hα := hd.const_add a
    rw [add_zero] at hα
    have hl := half_contact_likelihood x hm ha hα (tendsto_const_nhds (x := b)) hd
      (tendsto_const_nhds (x := z)) hp
    apply le_of_tendsto hl
    filter_upwards [hp] with r hr
    simpa [joint] using hC (a+r,b,r,z) ⟨hr,rfl,hc⟩
  | third a hf he hm ha =>
    obtain ⟨p,hp,hl⟩ := NIGHeldThird.reachable x he hm ha
    exact le_of_tendsto hl (hp.mono fun r hr ↦ hC (p r) ⟨hr.1,hr.2,Or.inl hf⟩)

variable {x z B} {u : ℕ → Param}

private theorem tilt_eq {b : ℝ} (hp : ∀ᶠ k in atTop, u k ∈ domain z B)
    (hb : B = some b) : ∀ᶠ k in atTop, (u k).2.1 = b := by
  subst B
  exact hp.mono fun k hk ↦ by simpa [allowed, eq_comm] using hk.2.2

private theorem limit_held (hp : ∀ᶠ k in atTop, u k ∈ domain z B)
    {b : ℝ} (ht : Tendsto (fun k ↦ (u k).2.1) atTop (𝓝 b)) : allowed B b := by
  cases B with
  | none => exact Or.inl rfl
  | some c =>
    have he : b = c := tendsto_nhds_unique ht
      (tendsto_const_nhds.congr' ((tilt_eq hp rfl).mono fun _ hk ↦ hk.symm))
    exact Or.inr (congrArg some he.symm)

private theorem location_eq (hp : ∀ᶠ k in atTop, u k ∈ domain z B)
    {y : ℝ} (ht : Tendsto (fun k ↦ (u k).2.2.2) atTop (𝓝 y)) : y = z :=
  tendsto_nhds_unique ht (tendsto_const_nhds.congr' (hp.mono fun _ hk ↦ hk.2.1.symm))

private theorem free_of_gap (hp : ∀ᶠ k in atTop, u k ∈ domain z B) {t : ℝ}
    (ha : Tendsto (fun k ↦ (u k).1) atTop atTop)
    (ht : Tendsto (fun k ↦ (u k).1 - |(u k).2.1|) atTop (𝓝 t)) : B = none := by
  cases B with
  | none => rfl
  | some b =>
    obtain ⟨k,hk,h₁,h₂⟩ := ((tilt_eq hp rfl).and
      ((ha.eventually (eventually_gt_atTop (t + 1 + |b|))).and
        (ht.eventually (gt_mem_nhds (lt_add_one t))))).exists
    rw [hk] at h₂
    linarith

private theorem compare_trace (hn : 0 < n) (hi : ∃ i, x i ≠ z)
    (hp : ∀ᶠ k in atTop, u k ∈ domain z B) {L : ℝ} (hpos : 0 < L)
    (hl : Tendsto (joint x ∘ u) atTop (𝓝 L)) (h : Trace x u L) :
    (∃ v, Face x z B v ∧ L ≤ v) ∨ ∃ p ∈ domain z B, L < joint x p := by
  have hz := hp.mono fun _ hk ↦ hk.2.1
  cases h with
  | normal κ c hk hd he =>
    exact Or.inl ⟨_, .normal κ c hk (fun b hb ↦
      NIGHeldNormal.center_eq hk hz (tilt_eq hp hb) hd), he.le⟩
  | boundedShape a b d y ha hb hd _ hβ _ hμ _ he =>
    have := location_eq hp hμ
    subst y
    obtain ⟨p,hp',⟨hz',hb'⟩,hlt⟩ := bounded_shape_excluded_held (z := z) x hn ha hb hd
    exact Or.inr ⟨p,⟨hp',hz',hb'.symm ▸ limit_held hp hβ⟩,he.trans_lt hlt⟩
  | inverseGaussian s h t y hs hh ht ha hμ hgap _ he =>
    have := location_eq hp hμ
    subst y
    have hf := free_of_gap hp ha hgap
    rcases ht.eq_or_lt with rfl | ht
    · obtain ⟨p,hp',hz',hlt⟩ := levy_excluded_held (z := z) x hn hs hh
      exact Or.inr ⟨p,⟨hp',hz',Or.inl hf⟩,he.trans_lt hlt⟩
    · exact Or.inl ⟨_, .ig s h t hf hs hh ht, he.le⟩
  | halfMass y a b v hm ha hb _ hβ _ hμ _ _ hu =>
    have := location_eq hp hμ
    subst y
    exact Or.inl ⟨_, .half a b hm ha hb (limit_held hp hβ), hu⟩
  | thirdMass y s T hs hside hm ha hd hμ hh hT ht hr _ =>
    have := location_eq hp hμ
    subst y
    have he : extreme x z := by
      rcases hs with rfl | rfl
      · exact Or.inl fun i ↦ sub_nonneg.mp (by simpa using hside i)
      · exact Or.inr fun i ↦ sub_nonpos.mp (by simpa using hside i)
    obtain ⟨a,ha',hu⟩ := NIGHeldThird.upper x hi (hp.mono fun _ hk ↦ hk.1)
      hz hpos hl hs hside hm ha hd hμ hh hT ht hr
    exact Or.inl ⟨_, .third a (free_of_gap hp ha ht) he hm ha', hu⟩

private theorem held_escape (hp : ∀ᶠ k in atTop, u k ∈ domain z B)
    (he : escapes (domain z B) u) : escaping u := by
  rintro ⟨p,hp',φ,hφ,ht⟩
  have h : ∀ᶠ k in atTop, (u ∘ φ) k ∈ domain z B := hφ.tendsto_atTop.eventually hp
  exact he ⟨p,⟨hp',location_eq h (continuous_snd.snd.snd.tendsto p |>.comp ht),
    limit_held h (continuous_snd.fst.tendsto p |>.comp ht)⟩,φ,hφ,ht⟩

private theorem competitive (hi : ∃ i, x i ≠ z) {i j : Fin n} (hij : x i < x j)
    (hm : safe x z B) {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ domain z B) (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k))
    (hx : escapes (domain z B) u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ L > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧ Trace x (u ∘ φ) L := by
  obtain ⟨φ,hφ,h | ⟨_,_,_,h⟩⟩ := all_competitive_escape_subsequence x hij he
    (hp.mono fun _ hk ↦ hk.1) hL (held_escape hp hx)
  · exact ⟨φ,hφ,h⟩
  have hd : ∀ᶠ k in atTop, (u ∘ φ) k ∈ domain z B := hφ.tendsto_atTop.eventually hp
  exfalso
  cases h with
  | boundedShape y _ _ hexc _ _ _ _ _ hμ _ =>
    exact hexc.not_ge (location_eq hd hμ ▸ hm.1 : 2 * multiplicity x y ≤ n)
  | largeShape y hexc ha hδ hμ _ _ =>
    have := location_eq hd hμ
    subst y
    rcases hexc with h | ⟨hext,h⟩
    · exact h.not_ge hm.1
    cases B with
    | none => exact h.not_ge (hm.2 rfl hext)
    | some b =>
      obtain ⟨i',hi'⟩ := hi
      have hl := NIGHeldRate.fixed_rate_vanishes x hi' hm.1 ha hδ
        (hd.mono fun _ hk ↦ hk.2.1) (tilt_eq hd rfl) (hd.mono fun _ hk ↦ hk.1)
      exact he.not_ge (ge_of_tendsto hl (hφ.tendsto_atTop.eventually hL))

private theorem necessary (hn : 0 < n) {p : Param} (hp : p ∈ domain z B)
    (hmax : IsMaxOn (joint x) (domain z B) p) :
    (∃ i j, x i < x j) ∧ safe x z B := by
  have hz := hp.2.1
  have hb : |p.2.1| < p.1 := hp.1.2
  refine ⟨?_,?_,?_⟩
  · by_contra! h
    let i : Fin n := ⟨0,hn⟩
    have hc (j : Fin n) : x j = x i := le_antisymm (h i j) (h j i)
    obtain ⟨a,d,hd,ha,hi⟩ :=
      NIGHeldConstants.constant_improvement hn x (x i) p.2.2.2 hc hp.1.1 hb
    exact hi.not_ge (hmax (show (a,p.2.1,d,p.2.2.2) ∈ domain z B from
      ⟨⟨hd,ha⟩,hz,hp.2.2⟩))
  · by_contra! hm
    obtain ⟨d,hd,hi⟩ := half_mass_collapse x z p.1 p.2.1 hb hm (joint x p)
    exact hi.not_ge (hmax (show (p.1,p.2.1,d,z) ∈ domain z B from
      ⟨⟨hd.1,hb⟩,rfl,hp.2.2⟩))
  · intro hf he
    by_contra! hm
    obtain ⟨q,hq,hz',hi⟩ := NIGHeldThird.unbounded x he hm (joint x p)
    exact hi.not_ge (hmax (show q ∈ domain z B from ⟨hq,hz',Or.inl hf⟩))

variable (x z B)

/-- Both masks share the compactness argument. An escaping maximizing
sequence must meet a retained face or allow a strict feasible improvement. -/
theorem attainment_iff (hn : 0 < n) :
    (∃ p ∈ domain z B, IsMaxOn (joint x) (domain z B) p) ↔
      (∃ i j, x i < x j) ∧ safe x z B ∧
        ∃ p ∈ domain z B, sSup {v | Face x z B v} ≤ joint x p := by
  classical
  obtain ⟨v,hv,hface⟩ := normal_exists x z B
  constructor
  · rintro ⟨p,hp,hmax⟩
    obtain ⟨hij,hm⟩ := necessary hn hp hmax
    exact ⟨hij,hm,p,hp,csSup_le ⟨v,hface⟩ (fun _ hf ↦ face_le x z B
      (fun _ hq ↦ hmax hq) hf)⟩
  rintro ⟨⟨i,j,hij⟩,hm,p,hp,hpL⟩
  have hi : ∃ i, x i ≠ z := by
    by_contra! h
    exact hij.ne ((h i).trans (h j).symm)
  let D := domain z B
  let A := joint x '' D
  let M := sSup A
  have hc : ContinuousOn (joint x) D := (joint_continuousOn x).mono fun _ h ↦ h.1
  have hA : BddAbove A := by
    apply bddAbove_of_finiteCompetitiveEscapes hc
    intro u ε he hu hL hx
    obtain ⟨φ,hφ,L,_,hl,_⟩ := competitive hi hij hm he hu hL hx
    exact ⟨φ,hφ,L,hl⟩
  have hbound (q : Param) (hq : q ∈ D) : joint x q ≤ M :=
    le_csSup hA (mem_image_of_mem _ hq)
  by_cases he : M ≤ joint x p
  · exact ⟨p,hp,fun q hq ↦ (hbound q hq).trans he⟩
  have hF : BddAbove {v | Face x z B v} := ⟨M,fun _ hf ↦ face_le x z B hbound hf⟩
  have hM : 0 < M := hv.trans_le (face_le x z B hbound hface)
  obtain ⟨w,_,hw,hmw⟩ := exists_seq_tendsto_sSup ⟨_,mem_image_of_mem _ hp⟩ hA
  choose u hu hju using hmw
  have hlim : Tendsto (joint x ∘ u) atTop (𝓝 M) := hw.congr (fun k ↦ (hju k).symm)
  by_cases hx : escapes D u
  · have hf : ∀ᶠ k in atTop, M/2 ≤ joint x (u k) :=
      (hlim.eventually (eventually_gt_nhds (half_lt_self hM))).mono (fun _ hk ↦ hk.le)
    obtain ⟨φ,hφ,L,hpos,hl,ht⟩ :=
      competitive hi hij hm (half_pos hM) (Eventually.of_forall hu) hf hx
    have hEq : L = M := tendsto_nhds_unique hl (hlim.comp hφ.tendsto_atTop)
    have hu' : ∀ᶠ k in atTop, (u ∘ φ) k ∈ D := Eventually.of_forall fun k ↦ hu (φ k)
    rcases compare_trace hn hi hu' hpos hl ht with ⟨r,hr,hle⟩ | ⟨q,hq,hlt⟩
    · exact (he (hEq.ge.trans (hle.trans ((le_csSup hF hr).trans hpL)))).elim
    · exact (hlt.not_ge ((hbound q hq).trans hEq.ge)).elim
  · obtain ⟨q,hq,φ,hφ,ht⟩ := Classical.not_not.mp hx
    have hwithin := tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ht
      (Eventually.of_forall (fun k ↦ hu (φ k)))
    have hEq : joint x q = M := tendsto_nhds_unique ((hc q hq).tendsto.comp hwithin)
      (hlim.comp hφ.tendsto_atTop)
    exact ⟨q,hq,fun r hr ↦ (hbound r hr).trans hEq.ge⟩

/-- With tilt and location held, only the constrained normal and eligible
half-mass envelope enter the comparison. -/
theorem beta_mu_criterion (b : ℝ) (hn : 0 < n) :
    (∃ p ∈ domain z (some b), IsMaxOn (joint x) (domain z (some b)) p) ↔
      (∃ i j, x i < x j) ∧ 2 * multiplicity x z ≤ n ∧
        ∃ p ∈ domain z (some b), sSup {v | Face x z (some b) v} ≤ joint x p := by
  simpa [safe] using attainment_iff x z (some b) hn

/-- With location alone held, the extreme one-third test and both oriented
inverse Gaussian families also enter the comparison. -/
theorem mu_criterion (hn : 0 < n) :
    (∃ p ∈ domain z none, IsMaxOn (joint x) (domain z none) p) ↔
      (∃ i j, x i < x j) ∧
      (2 * multiplicity x z ≤ n ∧ (extreme x z → 3 * multiplicity x z ≤ n)) ∧
        ∃ p ∈ domain z none, sSup {v | Face x z none v} ≤ joint x p := by
  simpa [safe] using attainment_iff x z none hn

end

end UnivariateML.NIGHeldCriterion
