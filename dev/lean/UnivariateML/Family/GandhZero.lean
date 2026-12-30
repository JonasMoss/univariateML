module

public import UnivariateML.Family.Gandh

/-!
# Fixed-shape likelihood for Tukey g-and-h at h = 0

When g is nonzero the support depends on both median and scale. We use
the original feasible graph in log scale and normal coordinates. The
Jacobian contributes a linear term in these coordinates. The quadratic
Gaussian penalty therefore keeps every upper level set compact once the
sample or a held parameter prevents a scale collapse.

## Deviations

These are finite-sample results. They include g = 0 and both signs of
the one-sided model, with the endpoint itself excluded from the support.
They do not assert uniqueness or a statistical limit theorem.
-/

@[expose] public section

open Real Set

namespace UnivariateML.GandhZero

open GQuantile Gandh

noncomputable section

variable {n : ℕ}

theorem support {μ σ g z x : ℝ} (hs : 0 < σ) (hx : forward (shape g) μ σ 0 z = x) :
    0 < σ + g * (x - μ) := by
  rw [← hx]
  by_cases hg : g = 0
  · simpa [hg] using hs
  · have he : σ + g * (forward (shape g) μ σ 0 z - μ) = σ * exp (g*z) := by
      simp only [forward,shape,base,hg,↓reduceIte,zero_mul,exp_zero,mul_one]
      field_simp
      ring
    rw [he]
    positivity

theorem inverse {μ σ g x : ℝ} (hs : 0 < σ) (hx : 0 < σ + g * (x - μ)) :
    ∃ z, forward (shape g) μ σ 0 z = x := by
  by_cases hg : g = 0
  · refine ⟨(x-μ)/σ, ?_⟩
    simp only [forward,shape,base,hg,↓reduceIte,zero_mul,exp_zero,mul_one]
    field_simp
    ring
  · let d := (σ + g * (x-μ)) / σ
    have hd : 0 < d := div_pos hx hs
    refine ⟨log d / g,?_⟩
    simp only [forward,shape,base,hg,↓reduceIte,zero_mul,exp_zero,mul_one,
      mul_div_cancel₀ _ hg,exp_log hd]
    unfold d
    field_simp
    ring

private theorem feasible (x : Fin n → ℝ) {g μ σ : ℝ} (hs : 0 < σ)
    (hx : ∀ i, 0 < σ + g * (x i - μ)) {H : Holds} (hh : H μ σ g 0) :
    (values shape x H).Nonempty := by
  choose z hz using fun i ↦ inverse hs (hx i)
  exact ⟨_,μ,σ,g,0,z,hh,hs,le_rfl,hz,fun i ↦ (regular g).positive hs le_rfl _,rfl⟩

private theorem with_median (x : Fin n → ℝ) (j : Fin n) (μ g : ℝ) :
    ∃ σ > 0, ∀ i, 0 < σ + g * (x i - μ) := by
  obtain ⟨l,_,hl⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |g * (x i - μ)|)
    ⟨j,Finset.mem_univ _⟩
  refine ⟨1 + |g * (x l - μ)|,by positivity,fun i ↦ ?_⟩
  linarith [hl i (Finset.mem_univ _),neg_le_abs (g * (x i - μ))]

private theorem with_scale (x : Fin n → ℝ) (j : Fin n) (g : ℝ) {σ : ℝ} (hs : 0 < σ) :
    ∃ μ, ∀ i, 0 < σ + g * (x i - μ) := by
  obtain ⟨l,_,hl⟩ := Finset.exists_min_image Finset.univ (fun i ↦ g * x i)
    ⟨j,Finset.mem_univ _⟩
  refine ⟨x l,fun i ↦ ?_⟩
  linarith [hl i (Finset.mem_univ _)]

private theorem growth (g z : ℝ) : |base g z| ≤ exp ((1 + |g|)*|z|) := by
  have he : |z| ≤ exp |z| := by linarith [add_one_le_exp |z|]
  rw [add_mul,one_mul,exp_add,← abs_mul]
  by_cases hg : g = 0
  · simpa [base,hg] using he
  have aux (u : ℝ) : |exp u - 1| ≤ |u| * exp |u| := by
    have hd := mul_le_mul_of_nonneg_right (add_one_le_exp (-u)) (exp_pos u).le
    rw [add_mul,one_mul,← exp_add,neg_add_cancel,exp_zero] at hd
    rcases le_total 0 u with h|h
    · rw [abs_of_nonneg (sub_nonneg.mpr (one_le_exp_iff.mpr h)),abs_of_nonneg h]
      linarith
    · rw [abs_of_nonpos (sub_nonpos.mpr (exp_le_one_iff.mpr h)),abs_of_nonpos h]
      linarith [add_one_le_exp u,
        le_mul_of_one_le_right (neg_nonneg.mpr h) (one_le_exp_iff.mpr (neg_nonneg.mpr h))]
  simp only [base,hg,↓reduceIte,abs_div]
  rw [div_le_iff₀ (abs_pos.mpr hg)]
  calc
    _ ≤ |g*z| * exp |g*z| := aux _
    _ = |z| * exp |g*z| * |g| := by rw [abs_mul]; ring
    _ ≤ _ := by gcongr

private abbrev Point (n : ℕ) := ℝ × (Fin n → ℝ)

private def shift (g : ℝ) (p : Point n) (i : Fin n) := exp (-p.1) * base g (p.2 i)

private def median (x : Fin n → ℝ) (j : Fin n) (g : ℝ) (p : Point n) :=
  x j - shift g p j

private def graph (x : Fin n → ℝ) (j : Fin n) (g : ℝ) : Set (Point n) :=
  {p | ∀ i, median x j g p + shift g p i = x i}

private theorem shift_cont (g : ℝ) (i : Fin n) : Continuous (fun p : Point n ↦ shift g p i) :=
  (continuous_fst.neg.rexp).mul ((regular g).contB.comp
    ((continuous_apply i).comp continuous_snd))

private theorem graph_closed (x : Fin n → ℝ) (j : Fin n) (g : ℝ) :
    IsClosed (graph x j g) := by
  rw [graph,ofPred_forall]
  exact isClosed_iInter fun i ↦ isClosed_eq
    ((continuous_const.sub (shift_cont g j)).add (shift_cont g i)) continuous_const

private theorem shift_bound (g : ℝ) (p : Point n) (i : Fin n) {q : ℝ} (hq : |p.2 i| ≤ q) :
    |shift g p i| ≤ exp (-p.1 + (1 + |g|)*q) := by
  rw [shift,abs_mul,abs_of_pos (exp_pos _),exp_add]
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  exact (growth g _).trans (exp_le_exp.mpr (mul_le_mul_of_nonneg_left hq (by positivity)))

private def total (g : ℝ) (p : Point n) :=
  ∑ i, (p.1 - g * p.2 i - (p.2 i)^2 / 2)

private theorem total_cont (g : ℝ) : Continuous (total (n := n) g) := by
  unfold total
  fun_prop

private theorem total_eq (g : ℝ) (p : Point n) :
    total g p = ∑ i, score (shape g) (exp (-p.1)) 0 (p.2 i) := by
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [score,jac,shape,zero_mul,exp_zero,mul_one,add_zero,log_mul
    (exp_pos _).ne' (exp_pos _).ne',log_exp]
  ring

private theorem total_upper (g : ℝ) (p : Point n) (m : Fin n)
    (hq : ∀ i, |p.2 i| ≤ |p.2 m|) :
    total g p ≤ n * (p.1 + |g| * |p.2 m|) - |p.2 m| ^ 2 / 2 := by
  have h : total g p ≤ ∑ i : Fin n, (p.1 + |g| * |p.2 m| - (p.2 i)^2 / 2) := by
    refine Finset.sum_le_sum fun i _ ↦ ?_
    have hl := neg_le_abs (g * p.2 i)
    rw [abs_mul] at hl
    linarith [mul_le_mul_of_nonneg_left (hq i) (abs_nonneg g)]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul] at h
  rw [sq_abs]
  exact h.trans (sub_le_sub le_rfl
    (Finset.single_le_sum (f := fun i ↦ (p.2 i)^2 / 2)
      (fun i _ ↦ by positivity) (Finset.mem_univ m)))

/-- A linear upper bound on minus log scale suffices. The residual quadratic
term controls the entire vector of latent coordinates. -/
private theorem compact_level (j : Fin n) {T : Set (Point n)} (hT : IsClosed T)
    (g D : ℝ) (hbnd : ∀ p ∈ T, ∀ q, (∀ i, |p.2 i| ≤ q) → p.1 ≤ D + (1 + |g|) * q)
    (b : ℝ) : IsCompact (T ∩ {p | b ≤ total g p}) := by
  let A := 1 + 2*|g|
  let R := n * D - b + (n*A)^2 + 1
  let lo : Point n := (b/n - |g| * R, fun _ ↦ -R)
  let hi : Point n := (D + (1 + |g|) * R, fun _ ↦ R)
  apply (isCompact_Icc (a := lo) (b := hi)).of_isClosed_subset
    (hT.inter (isClosed_le continuous_const (total_cont g)))
  rintro p ⟨hp,hb⟩
  change b ≤ total g p at hb
  obtain ⟨m,_,hm⟩ := Finset.exists_max_image Finset.univ (fun l ↦ |p.2 l|)
    ⟨j,Finset.mem_univ _⟩
  let q := |p.2 m|
  have hn : 0 < (n:ℝ) := by exact_mod_cast (Nat.zero_le j.val).trans_lt j.isLt
  have hq (i : Fin n) : |p.2 i| ≤ q := hm i (Finset.mem_univ _)
  have ht := hbnd p hp q hq
  have ht' : p.1 + |g| * q ≤ D + A*q := by unfold A; linarith
  have hb' : b ≤ n * (p.1 + |g| * q) - q ^ 2 / 2 := hb.trans (total_upper g p m hq)
  have hr : q ≤ R := by
    unfold R
    linarith [mul_le_mul_of_nonneg_left ht' hn.le,sq_nonneg (q/2 - n*A),
      sq_nonneg (q/2 - 1)]
  have hz (i : Fin n) : -R ≤ p.2 i ∧ p.2 i ≤ R := abs_le.mp ((hq i).trans hr)
  refine ⟨⟨?_, fun i ↦ (hz i).1⟩, ⟨?_, fun i ↦ (hz i).2⟩⟩
  · change b/n - |g| * R ≤ p.1
    rw [sub_le_iff_le_add,div_le_iff₀ hn]
    linarith [sq_nonneg q,mul_le_mul_of_nonneg_left hr
      (show 0 ≤ (n:ℝ)*|g| by positivity)]
  · exact ht.trans (add_le_add_right (mul_le_mul_of_nonneg_left hr (by positivity)) _)

private theorem section_mle (x : Fin n → ℝ) (j : Fin n) (g : ℝ)
    (P : ℝ → ℝ → Prop) (hp : ∃ μ σ, 0 < σ ∧ (∀ i, 0 < σ + g * (x i - μ)) ∧ P μ σ)
    (hc : IsClosed {p : Point n | P (median x j g p) (exp (-p.1))}) (D : ℝ)
    (hbnd : ∀ p ∈ graph x j g, P (median x j g p) (exp (-p.1)) →
      ∀ q, (∀ i, |p.2 i| ≤ q) → p.1 ≤ D + (1 + |g|) * q) :
    ∃ v, IsGreatest (values shape x fun μ σ a b ↦ a = g ∧ b = 0 ∧ P μ σ) v := by
  let T := graph x j g ∩ {p : Point n | P (median x j g p) (exp (-p.1))}
  have hc' : IsClosed T := (graph_closed x j g).inter hc
  have he : values shape x (fun μ σ a b ↦ a = g ∧ b = 0 ∧ P μ σ) = total g '' T := by
    ext v
    constructor
    · rintro ⟨μ,σ,a,b,z,⟨ha,hb,hh⟩,hs,_,hx,_,rfl⟩
      subst a
      subst b
      simp only [forward,shape,zero_mul,exp_zero,mul_one] at hx
      have hm : median x j g (-log σ,z) = μ := by
        simp only [median,shift,neg_neg,exp_log hs]
        linarith [hx j]
      refine ⟨(-log σ,z),⟨?_,?_⟩,?_⟩
      · intro i
        rw [hm]
        simpa only [shift,neg_neg,exp_log hs] using hx i
      · change P (median x j g (-log σ,z)) (exp (- -log σ))
        rwa [hm,neg_neg,exp_log hs]
      · simp [total_eq,exp_log hs]
    · rintro ⟨p,⟨hg,hh⟩,rfl⟩
      refine ⟨median x j g p,exp (-p.1),g,0,p.2,⟨rfl,rfl,hh⟩,exp_pos _,
        le_rfl,?_,fun _ ↦ (regular g).positive (exp_pos _) le_rfl _,(total_eq g p).symm⟩
      intro i
      simpa only [shift,forward,shape,zero_mul,exp_zero,mul_one] using hg i
  obtain ⟨μ,σ,hs,hx,hm⟩ := hp
  have hn := feasible x hs hx (H := fun m s a b ↦ a = g ∧ b = 0 ∧ P m s) ⟨rfl,rfl,hm⟩
  rw [he] at hn ⊢
  obtain ⟨_,p,hp,rfl⟩ := hn
  have hco := compact_level j hc' g D (fun p h ↦ hbnd p h.1 h.2) (total g p)
  obtain ⟨q,hq,hmax⟩ := hco.exists_isMaxOn
    ⟨p,hp,le_refl (total g p)⟩ (total_cont g).continuousOn
  refine ⟨total g q,⟨q,hq.1,rfl⟩,?_⟩
  rintro _ ⟨r,hr,rfl⟩
  rcases le_total (total g p) (total g r) with h|h
  · exact hmax ⟨hr,h⟩
  · exact h.trans hq.2

/-- Holding skew with h = 0, location and scale jointly attain a maximum
exactly for a nonconstant sample. -/
theorem held_shapes_iff (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) :
    (∃ v, IsGreatest (values shape x fun _ _ a b ↦ a = g ∧ b = 0) v) ↔
      ∃ i j, x i ≠ x j := by
  constructor
  · rintro ⟨v,hv⟩
    by_contra h
    let j : Fin n := ⟨0,hn⟩
    have hx (i : Fin n) : x i = x j := by
      by_contra he
      exact h ⟨i,j,he⟩
    exact constant (regular g) x j hx (le_refl (0:ℝ))
      (H := fun _ _ a b ↦ a = g ∧ b = 0) (fun _ ↦ ⟨rfl,rfl⟩) ⟨v,hv.2⟩
  · rintro ⟨i,j,hij⟩
    obtain ⟨σ,hs,hσ⟩ := with_median x j 0 g
    have he := section_mle x j g (fun _ _ ↦ True) ⟨0,σ,hs,hσ,trivial⟩
      (by simp) (-log (|x i - x j| / 2))
    simp only [and_true] at he
    apply he
    intro p hp _ q hq
    have he' : x i - x j = shift g p i - shift g p j := by linarith [hp i,hp j]
    have hu : |x i - x j| / 2 ≤ exp (-p.1 + (1 + |g|) * q) := by
      rw [he']
      linarith [abs_sub (shift g p i) (shift g p j),shift_bound g p i (hq i),
        shift_bound g p j (hq j)]
    have hd := abs_pos.mpr (sub_ne_zero.mpr hij)
    have hl := log_le_log (half_pos hd) hu
    rw [log_exp] at hl
    linarith

/-- With scale also held, a median can always be fitted. -/
theorem median_only (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) {σ : ℝ} (hs : 0 < σ) :
    ∃ v, IsGreatest (values shape x fun _ s a b ↦ a = g ∧ b = 0 ∧ s = σ) v := by
  let j : Fin n := ⟨0,hn⟩
  obtain ⟨μ,hμ⟩ := with_scale x j g hs
  refine section_mle x j g (fun _ s ↦ s = σ) ⟨μ,σ,hs,hμ,rfl⟩
    (isClosed_eq (by fun_prop) continuous_const) (-log σ) ?_
  intro p _ h q hq
  have ht : p.1 = -log σ := by rw [← h,log_exp,neg_neg]
  have hq0 := (abs_nonneg _).trans (hq j)
  exact ht.trans_le (le_add_of_nonneg_right (by positivity))

/-- With median also held, a maximizing scale exists precisely when
not all observations equal the held median. -/
theorem scale_only_iff (hn : 0 < n) (x : Fin n → ℝ) (μ g : ℝ) :
    (∃ v, IsGreatest (values shape x fun m _ a b ↦ a = g ∧ b = 0 ∧ m = μ) v) ↔
      ∃ i, x i ≠ μ := by
  constructor
  · rintro ⟨v,hv⟩
    by_contra! h
    let j : Fin n := ⟨0,hn⟩
    exact constant (regular g) x j (fun i ↦ (h i).trans (h j).symm) (le_refl (0:ℝ))
      (H := fun m _ a b ↦ a = g ∧ b = 0 ∧ m = μ)
      (fun _ ↦ ⟨rfl,rfl,h j⟩) ⟨v,hv.2⟩
  · rintro ⟨j,hj⟩
    obtain ⟨σ,hs,hσ⟩ := with_median x j μ g
    refine section_mle x j g (fun m _ ↦ m = μ) ⟨μ,σ,hs,hσ,rfl⟩
      (isClosed_eq (continuous_const.sub (shift_cont g j)) continuous_const)
      (-log |x j - μ|) ?_
    intro p hp hm q hq
    have he : x j - μ = shift g p j := by linarith [hp j]
    have hu : |x j - μ| ≤ exp (-p.1 + (1 + |g|) * q) := he.symm ▸ shift_bound g p j (hq j)
    have hl := log_le_log (abs_pos.mpr (sub_ne_zero.mpr hj)) hu
    rw [log_exp] at hl
    linarith

end
end UnivariateML.GandhZero
end
