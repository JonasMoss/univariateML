module

public import Asymptotics.Families.FKMLGlobalAttainment
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML feasibility with arbitrary coordinate holds

## Deviations
The positive likelihood convention excludes an identically zero objective.
All quantities here are real. Binary arithmetic is a separate layer.
-/

@[expose] public section
noncomputable section
open Filter Set Topology Real Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

/-- Signed distance from location on one side of the support. -/
def side (s a d : ℝ) : Prop := a ≤ 0 ∨ d < s / a ∨ (d = s / a ∧ a = 1)

private theorem reach {a b s d : ℝ} (hs : 0 < s) (hd : a ≤ 0 ∨ d < s / a) :
    ∃ u ∈ Ioo (0 : ℝ) (1 / 2), d < s * (tail a u - tail b (1 - u)) := by
  have h0 : Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) := nhdsWithin_le_nhds
  have ho := (tail_continuousAt (a:=b) (u:=1 - 0) (Or.inl (by norm_num))).tendsto.comp
    (tendsto_const_nhds.prodMk_nhds (h0.const_sub 1))
  have h : ∀ᶠ u in 𝓝[>] (0 : ℝ), d < s * (tail a u - tail b (1 - u)) := by
    rcases lt_trichotomy a 0 with ha|ha|ha
    · have he := (tendsto_rpow_neg_nhdsGT_zero ha).eventually
        (eventually_gt_atTop (1 - a * (d / s + 1)))
      filter_upwards [he,ho.eventually (gt_mem_nhds (show tail b (1 - 0) < 1 by simp [tail]))]
        with u hu hv
      change tail b (1 - u) < 1 at hv
      have h : d / s + 1 < tail a u := by
        rw [tail,ite_eq_right ha.ne,lt_div_iff_of_neg ha]
        linarith
      rw [mul_comm,← div_lt_iff₀ hs]
      linarith
    · subst a
      filter_upwards [tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot (-(d / s + 1))),
        ho.eventually (gt_mem_nhds (show tail b (1 - 0) < 1 by simp [tail]))] with u hu hv
      change tail b (1 - u) < 1 at hv
      rw [mul_comm,← div_lt_iff₀ hs]
      simp only [tail,ite_true] at *
      linarith
    have ht := (tail_continuousAt (u:=0) (Or.inr ha)).tendsto.comp
      (tendsto_const_nhds.prodMk_nhds h0)
    have hl := (ht.sub ho).const_mul s
    apply hl.eventually (lt_mem_nhds ?_)
    simpa [tail,ha.ne',zero_rpow ha.ne',div_eq_mul_inv] using hd.resolve_left ha.not_ge
  have hpos : ∀ᶠ u in 𝓝[>] (0 : ℝ), 0 < u := self_mem_nhdsWithin
  obtain ⟨u,hu,hl,hr⟩ := (h.and (hpos.and
    (h0.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2))))).exists
  exact ⟨u,⟨hl,hr⟩,hu⟩

variable {q : Chart} {x : ℝ}

theorem interior_witness (hq : q ∈ domain)
    (hl : q.2.1 ≤ 0 ∨ q.1.1 - x < q.1.2 / q.2.1)
    (hr : q.2.2 ≤ 0 ∨ x - q.1.1 < q.1.2 / q.2.2) :
    ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x := by
  obtain ⟨u,hu,hu'⟩ := reach (b:=q.2.2) hq.1 hl
  obtain ⟨v,hv,hv'⟩ := reach (b:=q.2.1) hq.1 hr
  have he : u ≤ 1 - v := by linarith [hu.2,hv.2]
  have hsub : Icc u (1 - v) ⊆ Ioo (0 : ℝ) 1 := fun _ h ↦
    ⟨hu.1.trans_le h.1,h.2.trans_lt (by linarith [hv.1])⟩
  have hc : ContinuousOn (physical q) (Icc u (1 - v)) :=
    fun w hw ↦ (physical_deriv q (hsub hw)).continuousAt.continuousWithinAt
  obtain ⟨w,hw,e⟩ := intermediate_value_Icc he hc
    (show x ∈ Icc (physical q u) (physical q (1 - v)) by
      unfold physical
      rw [sub_sub_cancel]
      constructor <;> linarith)
  exact ⟨w,hsub hw,e⟩

private theorem one_side {a b u s : ℝ} (hs : 0 < s) (hu : u ∈ Ioo (0 : ℝ) 1) :
    side s a (s * (tail a u - tail b (1 - u))) := by
  rcases le_or_gt a 0 with ha|ha
  · exact Or.inl ha
  have h := tail_pos_local b (show 1 - u ∈ Ioo (0 : ℝ) 1 from
    ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)
  have ht : tail a u < 1 / a := by
    rw [tail,ite_eq_right ha.ne']
    exact div_lt_div_of_pos_right (sub_lt_self _ (rpow_pos_of_pos hu.1 _)) ha
  refine Or.inr (Or.inl ?_)
  rw [show s / a = s * (1 / a) by ring]
  exact mul_lt_mul_of_pos_left (by linarith) hs

theorem density_pos_iff (hq : q ∈ domain) :
    0 < density x q ↔ side q.1.2 q.2.1 (q.1.1 - x) ∧ side q.1.2 q.2.2 (x - q.1.1) := by
  have hs := hq.1
  constructor
  · intro hp
    unfold density at hp
    split at hp
    · rename_i h
      obtain ⟨u,hu,rfl⟩ := h
      have l := one_side (a:=q.2.1) (b:=q.2.2) hs hu
      have r := one_side (a:=q.2.2) (b:=q.2.1) hs
        (show 1 - u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)
      rw [sub_sub_cancel] at r
      rw [physical,add_sub_cancel_left,show q.1.1 - (q.1.1 + q.1.2 *
        (tail q.2.2 (1 - u) - tail q.2.1 u)) = q.1.2 *
        (tail q.2.1 u - tail q.2.2 (1 - u)) by ring]
      exact ⟨l,r⟩
    split at hp
    · rename_i h
      have neg (a : ℝ) : side q.1.2 a (-q.1.2) := by
        rcases le_or_gt a 0 with ha|ha
        · exact Or.inl ha
        exact Or.inr (Or.inl ((neg_neg_of_pos hs).trans (div_pos hs ha)))
      rcases h with ⟨ha,rfl⟩|⟨hb,rfl⟩
      · simpa [ha,side,sub_eq_add_neg,add_assoc,add_comm,add_left_comm] using neg q.2.2
      · simpa [hb,side,sub_eq_add_neg,add_assoc,add_comm,add_left_comm] using neg q.2.1
    exact (lt_irrefl _ hp).elim
  rintro ⟨hl,hr⟩
  by_cases hc : contact q x
  · rw [contact_eq hq hc]; positivity
  have aux : ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x := by
    apply interior_witness hq
    · unfold side at hl
      rcases hl with h|h|⟨h,e⟩
      · exact Or.inl h
      · exact Or.inr h
      rw [e,div_one] at h
      exact (hc (.inl ⟨e,by linarith⟩)).elim
    unfold side at hr
    rcases hr with h|h|⟨h,e⟩
    · exact Or.inl h
    · exact Or.inr h
    rw [e,div_one] at h
    exact (hc (.inr ⟨e,by linarith⟩)).elim
  obtain ⟨u,hu,rfl⟩ := aux
  rw [density_on hq hu]
  exact weight_pos hq hu

/-- None denotes a free coordinate. -/
def allowed : Option ℝ → Set ℝ
  | none => univ
  | some y => {y}

theorem allowed_closed (m : Option ℝ) : IsClosed (allowed m) := by
  cases m
  · exact isClosed_univ
  exact isClosed_singleton

def holds (m s a b : Option ℝ) : Set Chart :=
  (allowed m ×ˢ allowed s) ×ˢ (allowed a ×ˢ allowed b)

theorem holds_closed (m s a b : Option ℝ) : IsClosed (holds m s a b) :=
  ((allowed_closed m).prod (allowed_closed s)).prod
    ((allowed_closed a).prod (allowed_closed b))

theorem default_mem (a : Option ℝ) (r : ℝ) : a.getD r ∈ allowed a := by
  cases a <;> simp [allowed]

def Valid (a : Option ℝ) := a.getD (-1) ∈ Icc (-1 : ℝ) 1

theorem side_mono {d e s a : ℝ} (h : side s a d) (hle : e ≤ d) : side s a e := by
  unfold side at *
  rcases h with h|h|⟨h,r⟩
  · exact Or.inl h
  · exact Or.inr (.inl (hle.trans_lt h))
  rcases hle.eq_or_lt with l|l
  · exact Or.inr (.inr ⟨l.trans h,r⟩)
  exact Or.inr (.inl (l.trans_eq h))

variable {n : ℕ} {m a b : Option ℝ} {s : ℝ}

theorem product_pos_iff (x : Fin n → ℝ) (hq : q ∈ domain) :
    0 < ∏ j, density (x j) q ↔
      ∀ j, side q.1.2 q.2.1 (q.1.1 - x j) ∧ side q.1.2 q.2.2 (x j - q.1.1) := by
  constructor
  · intro hp j
    apply (density_pos_iff hq).mp
    exact (density_nonneg hq _).lt_of_ne fun h ↦
      hp.ne (Finset.prod_eq_zero (Finset.mem_univ j) h.symm).symm
  exact fun h ↦ Finset.prod_pos fun j _ ↦ (density_pos_iff hq).mpr (h j)

private theorem relax {u d : ℝ} (h : u ∈ allowed a) (hd : side s u d) :
    side s (a.getD (-1)) d := by
  cases a with
  | none => exact Or.inl (by norm_num)
  | some y =>
    have he : u = y := h
    exact he ▸ hd

/-- Positive maximization at fixed scale reduces to two inequalities at
the sample extremes. Only held positive shapes impose a restriction. -/
theorem fixed_support (x : Fin n → ℝ) {l r : Fin n}
    (hl : ∀ j, x l ≤ x j) (hr : ∀ j, x j ≤ x r)
    (hs : 0 < s) (ha : Valid a) (hb : Valid b) :
    (∃ q ∈ domain ∩ holds m (some s) a b, 0 < ∏ j, density (x j) q ∧
      IsMaxOn (fun z ↦ ∏ j, density (x j) z) (domain ∩ holds m (some s) a b) q) ↔
    ∃ μ ∈ allowed m, side s (a.getD (-1)) (μ - x l) ∧ side s (b.getD (-1)) (x r - μ) := by
  rw [fixed_scale_iff (Nat.zero_lt_of_lt l.isLt) x (holds_closed m (some s) a b)
    (s:=s) (fun _ h ↦ h.1.2)]
  constructor
  · rintro ⟨q,hq,h⟩
    have e : q.1.2 = s := hq.2.1.2
    have h' := (product_pos_iff x hq.1).mp h
    rw [e] at h'
    exact ⟨q.1.1,hq.2.1.1,relax hq.2.2.1 (h' l).1,relax hq.2.2.2 (h' r).2⟩
  rintro ⟨μ,hμ,h₁,h₂⟩
  let q : Chart := ((μ,s),a.getD (-1),b.getD (-1))
  have hq : q ∈ domain := ⟨hs,ha,hb⟩
  refine ⟨q,⟨hq,⟨hμ,rfl⟩,default_mem _ _,default_mem _ _⟩,(product_pos_iff x hq).mpr ?_⟩
  exact fun j ↦ ⟨side_mono h₁ (sub_le_sub_left (hl j) _),side_mono h₂ (sub_le_sub_right (hr j) _)⟩

/-- With free scale there is always a strictly positive trial. -/
theorem free_scale_trial (x : Fin n → ℝ) (m : Option ℝ) (ha : Valid a) (hb : Valid b) :
    ∃ q ∈ domain ∩ holds m none a b, 0 < ∏ j, density (x j) q := by
  let μ := m.getD 0
  let s := (∑ j, |x j - μ|) + 1
  have hs : 0 < s := by unfold s; positivity
  let q : Chart := ((μ,s),a.getD (-1),b.getD (-1))
  have hq : q ∈ domain := ⟨hs,ha,hb⟩
  refine ⟨q,⟨hq,⟨default_mem _ _,mem_univ _⟩,default_mem _ _,default_mem _ _⟩,
    (product_pos_iff x hq).mpr ?_⟩
  have aux {u d : ℝ} (hu : u ≤ 1) (hd : d < s) : side s u d := by
    rcases le_or_gt u 0 with h|h
    · exact Or.inl h
    exact Or.inr (.inl (hd.trans_le (le_div_iff₀ h |>.mpr (mul_le_of_le_one_right hs.le hu))))
  intro j
  have h : |x j - μ| < s := (Finset.single_le_sum (f:=fun i ↦ |x i - μ|)
    (fun _ _ ↦ abs_nonneg _) (Finset.mem_univ j)).trans_lt (lt_add_one _)
  exact ⟨aux ha.2 (by change μ - x j < s; linarith [(abs_lt.mp h).1]),aux hb.2 (abs_lt.mp h).2⟩

/-- Eliminate free location by intersecting the two half-lines. Equality of
their endpoints is feasible precisely when both endpoint heights are positive. -/
theorem free_location_overlap (l r s a b : ℝ) :
    (∃ μ ∈ allowed none, side s a (μ - l) ∧ side s b (r - μ)) ↔
    a ≤ 0 ∨ b ≤ 0 ∨ r - l < s / a + s / b ∨ (r - l = s / a + s / b ∧ a = 1 ∧ b = 1) := by
  unfold side
  constructor
  · rintro ⟨μ,_,hl,hr⟩
    rcases hl with hl|hl|⟨hl,ha⟩ <;> rcases hr with hr|hr|⟨hr,hb⟩ <;> grind
  rintro (ha|hb|h|⟨h,ha,hb⟩)
  · exact ⟨r - s / b + 1,mem_univ _,Or.inl ha,Or.inr (.inl (by linarith))⟩
  · exact ⟨l + s / a - 1,mem_univ _,Or.inr (.inl (by linarith)),Or.inl hb⟩
  · exact ⟨(l + s / a + r - s / b) / 2,mem_univ _,Or.inr (.inl (by linarith)),
      Or.inr (.inl (by linarith))⟩
  exact ⟨l + s / a,mem_univ _,Or.inr (.inr ⟨by linarith,ha⟩),Or.inr (.inr ⟨by linarith,hb⟩)⟩

/-- If the support intersection is empty every admissible product is zero. -/
theorem fixed_failure_iff (x : Fin n → ℝ) {l r : Fin n}
    (hl : ∀ j, x l ≤ x j) (hr : ∀ j, x j ≤ x r)
    (hs : 0 < s) (ha : Valid a) (hb : Valid b) :
    (∀ q ∈ domain ∩ holds m (some s) a b, (∏ j, density (x j) q) = 0) ↔
    ¬ ∃ μ ∈ allowed m, side s (a.getD (-1)) (μ - x l) ∧ side s (b.getD (-1)) (x r - μ) := by
  rw [← fixed_support x hl hr hs ha hb,
    fixed_scale_iff (Nat.zero_lt_of_lt l.isLt) x (holds_closed m (some s) a b)
      (s:=s) (fun _ h ↦ h.1.2)]
  constructor
  · rintro h ⟨q,hq,hp⟩
    exact hp.ne' (h q hq)
  intro h q hq
  exact le_antisymm (le_of_not_gt fun hp ↦ h ⟨q,hq,hp⟩)
    (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq.1 _)

end Asymptotics.FKMLGlobal
