module

public import UnivariateML.Generic.SS3Sequence

set_option linter.style.header false

/-! # Sequential comparison with boundary heights -/

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.SG4Envelope

variable {X : Type*} [TopologicalSpace X]

/-- A height is reachable at a chart point by a sequence of finite fits. -/
def Reaches (D : Set X) (f : X → ℝ) (b : X) (B : ℝ) : Prop :=
  ∃ p : ℕ → X, (∀ j, p j ∈ D) ∧ Tendsto p atTop (𝓝 b) ∧
    Tendsto (f ∘ p) atTop (𝓝 B)

/-- Two reachable boundary heights that tie can occur along one sequence. -/
theorem tied_limits {D : Set X} {f : X → ℝ} {a b : X} {B : ℝ}
    (ha : Reaches D f a B) (hb : Reaches D f b B) :
    ∃ p : ℕ → X, (∀ j, p j ∈ D) ∧ Tendsto (f ∘ p) atTop (𝓝 B) ∧
      Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b) := by
  obtain ⟨u,hu,hua,huB⟩ := ha
  obtain ⟨v,hv,hvb,hvB⟩ := hb
  let p (j : ℕ) := if j % 2 = 0 then u (j / 2) else v (j / 2)
  have hdiv : Tendsto (fun j : ℕ ↦ j / 2) atTop atTop := by
    refine tendsto_atTop.2 fun m ↦ ?_
    filter_upwards [eventually_ge_atTop (2*m)] with j hj
    omega
  refine ⟨p,fun j ↦ ?_, ?_, ?_, ?_⟩
  · unfold p
    split
    · exact hu _
    · exact hv _
  · apply tendsto_def.mpr
    intro s hs
    filter_upwards [(huB.comp hdiv).eventually hs,(hvB.comp hdiv).eventually hs] with j hj hk
    change f (p j) ∈ s
    unfold p
    split
    · exact hj
    · exact hk
  · exact hua.congr fun j ↦ by
      have h₁ : 2*j % 2 = 0 := by omega
      have h₂ : 2*j / 2 = j := by omega
      simp [p,h₁,h₂]
  · exact hvb.congr fun j ↦ by
      have h₂ : (2*j+1) / 2 = j := by omega
      simp [p,h₂]

/-- A limit of reachable point-height pairs is reachable. This diagonal
step permits first taking a shape limit at interior skew and then
approaching an endpoint skew. -/
theorem reaches_limit {Y : Type*} [PseudoMetricSpace Y]
    {D : Set Y} {f : Y → ℝ} {b : ℕ → Y} {B : ℕ → ℝ} {q : Y} {A : ℝ}
    (hb : Tendsto b atTop (𝓝 q)) (hB : Tendsto B atTop (𝓝 A))
    (hr : ∀ j, Reaches D f (b j) (B j)) :
    Reaches D f q A := by
  let e (j : ℕ) : ℝ := ((j : ℝ)+1)⁻¹
  have he (j : ℕ) : 0 < e j := inv_pos.mpr (by positivity)
  have helim : Tendsto e atTop (𝓝 0) := by
    exact tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_right atTop (1 : ℝ) tendsto_natCast_atTop_atTop)
  have h (j : ℕ) : ∃ p ∈ D, dist p (b j) < e j ∧ dist (f p) (B j) < e j := by
    obtain ⟨s,hs,hb',hB'⟩ := hr j
    obtain ⟨k,hk,hk'⟩ := ((hb'.eventually (Metric.ball_mem_nhds _ (he j))).and
      (hB'.eventually (Metric.ball_mem_nhds _ (he j)))).exists
    exact ⟨s k,hs k,hk,hk'⟩
  choose p hp hpb hpB using h
  refine ⟨p,hp,?_,?_⟩
  · apply Metric.tendsto_atTop.mpr
    intro ε hε
    obtain ⟨k,hk⟩ := Metric.tendsto_atTop.mp hb (ε/2) (half_pos hε)
    obtain ⟨m,hm⟩ := eventually_atTop.mp (helim.eventually (gt_mem_nhds (half_pos hε)))
    refine ⟨max k m,fun j hj ↦ ?_⟩
    have h₁ := hk j ((le_max_left _ _).trans hj)
    have h₂ := hm j ((le_max_right _ _).trans hj)
    linarith [dist_triangle (p j) (b j) q,hpb j]
  · apply Metric.tendsto_atTop.mpr
    intro ε hε
    obtain ⟨k,hk⟩ := Metric.tendsto_atTop.mp hB (ε/2) (half_pos hε)
    obtain ⟨m,hm⟩ := eventually_atTop.mp (helim.eventually (gt_mem_nhds (half_pos hε)))
    refine ⟨max k m,fun j hj ↦ ?_⟩
    have h₁ := hk j ((le_max_left _ _).trans hj)
    have h₂ := hm j ((le_max_right _ _).trans hj)
    change dist (f (p j)) A < ε
    linarith [dist_triangle (f (p j)) (B j) A,hpB j]

variable [TopologicalSpace.PseudoMetrizableSpace X]

/-- Compact localization plus pointwise upper face bounds gives the finite
witness test and classifies each convergent maximizing sequence. -/
theorem criterion_failure {D : Set X} {f : X → ℝ} {F : ℝ}
    (hc : ContinuousOn f D)
    (hband : ∀ a > 0, ∃ K : Set X, IsCompact K ∧ {x ∈ D | a ≤ f x} ⊆ K)
    (hF : 0 ≤ F)
    (hupper : ∀ p : ℕ → X, ∀ b ∉ D, (∀ j, p j ∈ D) →
      Tendsto p atTop (𝓝 b) → ∀ A > F, ∀ᶠ j in atTop, f (p j) < A)
    (hlower : ∀ M, (∀ y ∈ D, f y ≤ M) → F ≤ M)
    (hpos : ∃ y ∈ D, 0 < f y) :
    ((∃ y ∈ D, IsMaxOn f D y) ↔ ∃ y ∈ D, F ≤ f y) ∧
    ((¬ ∃ y ∈ D, IsMaxOn f D y) →
      IsLUB (f '' D) F ∧ 0 < F ∧
      ∀ p : ℕ → X, ∀ b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ closure D \ D) := by
  classical
  have hex : SS3Sequence.Exhausts D f (· = F) := by
    intro p hp
    by_cases hF' : ∀ A > F, ∀ᶠ j in atTop, f (p j) < A
    · exact ⟨id,strictMono_id,.inr ⟨F,rfl,hF'⟩⟩
    · push Not at hF'
      obtain ⟨a,ha,hfreq⟩ := hF'
      obtain ⟨K,hK,hsub⟩ := hband a (hF.trans_lt ha)
      have hk : ∃ᶠ j in atTop, p j ∈ K :=
        hfreq.mono fun j hj ↦ hsub ⟨hp j,hj⟩
      obtain ⟨b,_,φ,hφ,hlim⟩ := hK.tendsto_subseq' hk
      exact ⟨φ,hφ,if hb : b ∈ D then .inl ⟨b,hb,hlim⟩
        else .inr ⟨F,rfl,hupper (p ∘ φ) b hb (fun j ↦ hp (φ j)) hlim⟩⟩
  have hw {y : X} (hy : y ∈ D) (h : F ≤ f y) : ∃ z ∈ D, IsMaxOn f D z :=
    SS3Sequence.max_of_witness hc hex hy (by rintro _ rfl; exact h)
  refine ⟨⟨?_,fun ⟨y,hy,h⟩ ↦ hw hy h⟩,?_⟩
  · rintro ⟨y,hy,hm⟩
    exact ⟨y,hy,hlower _ fun _ hz ↦ hm hz⟩
  · intro hn
    have ht (y : X) (hy : y ∈ D) : f y < F :=
      lt_of_not_ge fun h ↦ hn (hw hy h)
    obtain ⟨y,hy,hypos⟩ := hpos
    have hFp := hypos.trans (ht y hy)
    refine ⟨⟨?_,?_⟩,hFp,?_⟩
    · rintro _ ⟨z,hz,rfl⟩
      exact (ht z hz).le
    · intro M hM
      exact hlower M fun z hz ↦ hM (mem_image_of_mem f hz)
    · intro p b hb hp hlim
      constructor
      · exact isClosed_closure.mem_of_tendsto hb (.of_forall fun j ↦ subset_closure (hp j))
      · intro hbD
        have hwithin := tendsto_nhdsWithin_iff.mpr ⟨hb,Eventually.of_forall hp⟩
        exact (ht b hbD).ne (tendsto_nhds_unique ((hc b hbD).tendsto.comp hwithin) hlim)

/-- Zero and the values assigned to excluded points in the limiting chart. -/
def faceHeights {X : Type*} (D C : Set X) (E : X → ℝ) : Set ℝ :=
  insert 0 (E '' (C \ D))

/-- A compact positive superlevel and sharp pointwise boundary bounds
give the exact witness criterion and classify every winning cluster. -/
theorem compare_faces {D C : Set X} {f E : X → ℝ} [T2Space X]
    (hc : ContinuousOn f D) (hpos : ∃ y ∈ D, 0 < f y)
    (hband : ∀ a > 0, ∃ K : Set X, IsCompact K ∧ K ⊆ C ∧ {y ∈ D | a ≤ f y} ⊆ K)
    (hupper : ∀ (p : ℕ → X) b, b ∈ C \ D → (∀ j, p j ∈ D) →
      Tendsto p atTop (𝓝 b) → ∀ A > E b, ∀ᶠ j in atTop, f (p j) < A)
    (hreach : ∀ b ∈ C \ D, ∀ M, (∀ y ∈ D, f y ≤ M) → E b ≤ M) :
    let F := sSup (faceHeights D C E)
    IsLUB (faceHeights D C E) F ∧
    ((∃ y ∈ D, IsMaxOn f D y) ↔ ∃ y ∈ D, F ≤ f y) ∧
    ((¬ ∃ y ∈ D, IsMaxOn f D y) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → X) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F) := by
  classical
  intro F
  let face (B : ℝ) := B ∈ faceHeights D C E
  have h₀ : face 0 := mem_insert _ _
  have hreach' (B : ℝ) (hB : face B) (M : ℝ) (hM : ∀ y ∈ D, f y ≤ M) : B ≤ M := by
    rcases mem_insert_iff.mp hB with rfl | ⟨b,hb,rfl⟩
    · obtain ⟨y,hy,hyp⟩ := hpos
      exact hyp.le.trans (hM y hy)
    · exact hreach b hb M hM
  have hex : SS3Sequence.Exhausts D f face := by
    intro p hp
    by_cases h : ∀ A > (0 : ℝ), ∀ᶠ j in atTop, f (p j) < A
    · exact ⟨id,strictMono_id,.inr ⟨0,h₀,h⟩⟩
    · push Not at h
      obtain ⟨a,ha,hfreq⟩ := h
      obtain ⟨K,hK,hKC,hKD⟩ := hband a ha
      have hk : ∃ᶠ j in atTop, p j ∈ K := hfreq.mono fun j hj ↦ hKD ⟨hp j,hj⟩
      obtain ⟨b,hb,φ,hφ,hl⟩ := hK.tendsto_subseq' hk
      refine ⟨φ,hφ,?_⟩
      by_cases hbD : b ∈ D
      · exact .inl ⟨b,hbD,hl⟩
      · have hbc : b ∈ C \ D := ⟨hKC hb,hbD⟩
        exact .inr ⟨E b,mem_insert_of_mem _ (mem_image_of_mem E hbc),
          hupper (p ∘ φ) b hbc (fun j ↦ hp (φ j)) hl⟩
  obtain ⟨hF,hnot⟩ := SS3Sequence.nonattainment_iff hc hex ⟨0,h₀⟩ hreach'
  refine ⟨hF,⟨?_,?_⟩,?_⟩
  · rintro ⟨y,hy,hm⟩
    exact ⟨y,hy,hF.2 fun B hB ↦ hreach' B hB (f y) fun _ hx ↦ hm hx⟩
  · rintro ⟨y,hy,hw⟩
    exact SS3Sequence.max_of_witness hc hex hy (fun _ hb ↦ (hF.1 hb).trans hw)
  · intro hn
    obtain ⟨hFU,hlt⟩ := hnot.mp hn
    obtain ⟨y,hy,hyp⟩ := hpos
    have hFp := hyp.trans (hlt y hy)
    obtain ⟨K,hK,hKC,hKD⟩ := hband (F/2) (half_pos hFp)
    refine ⟨hFU,?_⟩
    intro p b hb hp hf
    have hbK : b ∈ K := hK.isClosed.mem_of_tendsto hb
      ((hf.eventually (lt_mem_nhds (half_lt_self hFp))).mono fun j hj ↦ hKD ⟨hp j,hj.le⟩)
    have hbD : b ∉ D := by
      intro h
      have hwithin := tendsto_nhdsWithin_iff.mpr ⟨hb,Eventually.of_forall hp⟩
      exact (hlt b h).ne (tendsto_nhds_unique ((hc b h).tendsto.comp hwithin) hf)
    have hbd : b ∈ C \ D := ⟨hKC hbK,hbD⟩
    refine ⟨hbd,le_antisymm (hF.1 (mem_insert_of_mem _ (mem_image_of_mem E hbd))) ?_⟩
    by_contra! hB
    let a := (E b+F)/2
    have ha : E b < a := by dsimp [a]; linarith
    have haf : a < F := by dsimp [a]; linarith
    obtain ⟨j,hj,hj'⟩ := ((hupper p b hbd hp hb a ha).and
      (hf.eventually (lt_mem_nhds haf))).exists
    exact hj.not_gt hj'

end UnivariateML.SG4Envelope
end
