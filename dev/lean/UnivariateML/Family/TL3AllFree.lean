module

public import UnivariateML.Family.TLCollapse
public import UnivariateML.Family.TLHeldLocation
public import UnivariateML.Family.TLUnrestricted
public import UnivariateML.Family.TL3HeldMu
public import UnivariateML.Family.TL3HeldLambda

import Mathlib.Tactic

set_option linter.style.header false

/-! # Tukey lambda divergence and the exact half-atom trace

## Deviations

The critical height is reached on the centered lower shape face.
The compact comparison uses a strict small-scale collar and an
upper-semicontinuous lift retaining simultaneous uniform contacts.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.TL3AllFree

open LocScaleTukeyLambda TLHeldScale TLCollapse

/-- On the fitted interval a strict majority can diverge at the lower
shape endpoint. On the unrestricted interval every nonempty sample diverges. -/
private theorem all_free_divergent_paths {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    (∀ m, (n : ℝ) < 2*TLCollapse.multiplicity x m →
      ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
        (-1,(m,p)) ∈ fittedGraph x s ∧ B < fittedLikelihood s (-1,(m,p))) ∧
    (∀ B : ℝ, ∃ l > 1, ∃ s > 0, ∃ p : Fin n → ℝ,
      (x i,p) ∈ graph x l s ∧ B < graphLikelihood l s (x i,p)) := by
  constructor
  · intro m h B δ hδ
    obtain ⟨s,hs,p,hp,hB⟩ := majority_unbounded x m h B δ hδ
    exact ⟨s,hs,p,⟨by norm_num,hp⟩,hB⟩
  · intro B
    obtain ⟨l,hl,s,hs,p,hp,hB⟩ := TLUnrestricted.unrestricted_unbounded x i B
    refine ⟨l,hl,s,hs,p,?_,hB⟩
    rw [graph,ite_eq_right (show ¬ l ≤ 0 by linarith)]
    exact hp

/-- Each half-multiplicity atom reaches its exact critical height along
centered collapse at shape minus one. -/
private theorem half_atom_reaches {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x m) :
    ∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (-1,(m,p s)) ∈ fittedGraph x s) ∧
      Tendsto (fun s ↦ fittedLikelihood s (-1,(m,p s))) (𝓝[>] 0)
        (𝓝 (∏ j, if x j = m then weight (-1) (1/2) else 1/|x j-m|^2)) := by
  have he : ((n : ℝ)-TLCollapse.multiplicity x m)/(1 : ℝ)-TLCollapse.multiplicity x m = 0 := by
    rw [div_one]
    linarith
  have H := (TLHeldLocation.held_shape_location_failure x m (-1) hn).2
  rw [ite_eq_left (by norm_num : (-1 : ℝ) < 0)] at H
  obtain ⟨p,hp,hlim⟩ := (H.2.2 (by simpa only [neg_neg] using he)).2.2
  refine ⟨p,fun s hs ↦ ⟨by norm_num,hp s hs⟩,?_⟩
  norm_num [fittedLikelihood, Real.rpow_natCast] at hlim ⊢
  exact hlim

private theorem floor_density {m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : m+s*Q (-1) p=x) :
    0 < weight (-1) p/s ∧ weight (-1) p/s ≤ s/((x-m)^2+8*s^2) ∧
      (x ≠ m → weight (-1) p/s < s/((x-m)^2+8*s^2)) := by
  let q := 1-p
  have hq : 0 < q := sub_pos.mpr hp.2
  have hsum : p+q = 1 := by dsimp [q]; ring
  have hquant : Q (-1) p = (p-q)/(p*q) := by
    rw [Q,if_neg (by norm_num : (-1:ℝ) ≠ 0),quantile]
    change (p^(-1:ℝ)-q^(-1:ℝ))/(-1)=_
    rw [rpow_neg_one,rpow_neg_one]
    field_simp [hp.1.ne',hq.ne']
    <;> ring
  have hweight : weight (-1) p = 1/((p^2+q^2)/(p*q)^2) := by
    rw [weight,if_pos (by norm_num : (-1:ℝ)<1),show 1-(-1:ℝ)=2 by norm_num,rpow_two,rpow_two]
    change p^2*q^2/(p^2+q^2)=_
    field_simp
    <;> ring
  have hdifference : (p^2+q^2)/(p*q)^2 = (Q (-1) p)^2+2/(p*q) := by
    rw [hquant]
    field_simp [hp.1.ne',hq.ne']
    <;> ring
  have hphys : Q (-1) p = (x-m)/s := (eq_div_iff hs.ne').mpr (by rw [mul_comm]; linarith)
  have hsq : (p+q)^2 = 1 := by rw [hsum]; norm_num
  have hupper : p*q ≤ 1/4 := by nlinarith [sq_nonneg (p-q),hsq]
  have hupper' (h : x ≠ m) : p*q < 1/4 := by
    have hz : p ≠ q := by
      intro h'
      have hz : Q (-1) p=0 := by rw [hquant,h',sub_self,zero_div]
      exact h (by simpa [hz] using he.symm)
    nlinarith [sq_pos_of_ne_zero (sub_ne_zero.mpr hz),hsq]
  have hpositive : 0 < p*q := mul_pos hp.1 hq
  have hD : 8 ≤ 2/(p*q) := (le_div_iff₀ hpositive).mpr (by linarith)
  have hDs (h : x ≠ m) : 8 < 2/(p*q) := (lt_div_iff₀ hpositive).mpr
    (by linarith [hupper' h])
  have halg : (1/(((x-m)/s)^2+8))/s = s/((x-m)^2+8*s^2) := by
    field_simp [hs.ne']
    <;> ring
  rw [hweight,hdifference,hphys]
  refine ⟨by positivity,?_,?_⟩
  · rw [← halg]
    exact div_le_div_of_nonneg_right
      (one_div_le_one_div_of_le (by positivity) (add_le_add_right hD _)) hs.le
  · intro h
    rw [← halg]
    apply div_lt_div_of_pos_right _ hs
    exact one_div_lt_one_div_of_lt (by positivity) (add_lt_add_right (hDs h) _)

private theorem floor_pair {m s x y p q : ℝ} (hs : 0 < s) (hxy : y ≠ x)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hq : q ∈ Ioo (0 : ℝ) 1)
    (hx : m+s*Q (-1) p=x) (hy : m+s*Q (-1) q=y) :
    (weight (-1) p/s)*(weight (-1) q/s) < 1/(8*|y-x|^2) := by
  obtain ⟨hp₀,hp₁,hp₂⟩ := floor_density hs hp hx
  obtain ⟨hq₀,hq₁,hq₂⟩ := floor_density hs hq hy
  let A := (x-m)^2+8*s^2
  let B := (y-m)^2+8*s^2
  have hA : 0 < A := by dsimp [A]; positivity
  have hB : 0 < B := by dsimp [B]; positivity
  have hmul : (weight (-1) p/s)*(weight (-1) q/s) < (s/A)*(s/B) := by
    by_cases h : x = m
    · have hy' : y ≠ m := h ▸ hxy
      exact (mul_le_mul_of_nonneg_right hp₁ hq₀.le).trans_lt
        (mul_lt_mul_of_pos_left (hq₂ hy') (div_pos hs hA))
    · exact (mul_lt_mul_of_pos_right (hp₂ h) hq₀).trans_le
        (mul_le_mul_of_nonneg_left hq₁ (div_pos hs hA).le)
  apply hmul.trans_le
  rw [div_mul_div_comm,← sq]
  apply (div_le_div_iff₀ (mul_pos hA hB) (by positivity)).mpr
  rw [one_mul,sq_abs]
  have H : A*B-s^2*(8*(y-x)^2) = ((x-m)*(y-m)+8*s^2)^2 := by
    dsimp [A,B]
    ring
  linarith [sq_nonneg ((x-m)*(y-m)+8*s^2)]

private theorem floor_quantile_strict :
    StrictMonoOn (Q (-1)) (Ioo (0 : ℝ) 1) := by
  intro p hp q hq h
  simp only [Q, if_neg (by norm_num : (-1:ℝ) ≠ 0),quantile,rpow_neg_one,div_neg,div_one]
  have h₁ := inv_strictAnti₀ hp.1 h
  have h₂ := inv_strictAnti₀ (sub_pos.mpr hq.2) (sub_lt_sub_left h 1)
  linarith

/-- Every finite point on the fitted lower shape face falls strictly
below the critical height of each half-multiplicity atom. -/
theorem half_atom_floor_strict {n : ℕ} (x : Fin n → ℝ) (t m s : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (hs : 0 < s) (p : Fin n → ℝ)
    (hp : (m,p) ∈ graph x (-1) s) :
    graphLikelihood (-1) s (m,p) <
      ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2 := by
  classical
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  have hcard : S.card+T.card=n := by
    simpa only [Finset.card_univ,Fintype.card_fin] using
      (Finset.card_filter_add_card_filter_not (s := Finset.univ) (fun j : Fin n ↦ x j = t))
  have hk' : n = 2*S.card := by exact_mod_cast hk
  have hcard' : S.card = T.card := by omega
  have hS : S.Nonempty := Finset.card_pos.mp (by omega)
  have hT : T.Nonempty := Finset.card_pos.mp (by omega)
  obtain ⟨i,hi⟩ := hS
  have hx : x i=t := (Finset.mem_filter.mp hi).2
  let c := weight (-1) (p i)/s
  let B := weight (-1) (1/2)
  have hB : B = 1/8 := by norm_num [B,weight,rpow_two]
  rw [graph,if_pos (by norm_num : (-1:ℝ) ≤ 0)] at hp
  have he (j : Fin n) : m+s*Q (-1) (p j)=x j := (hp j).2
  have hcent : (∏ j ∈ S, weight (-1) (p j)/s) = c^S.card := by
    rw [← Finset.prod_const]
    apply Finset.prod_congr rfl
    intro j hj
    have hj' : x j=t := (Finset.mem_filter.mp hj).2
    have hq : Q (-1) (p j) = Q (-1) (p i) := by
      have H : s*Q (-1) (p j)=s*Q (-1) (p i) := by linarith only [he i,he j,hj',hx]
      exact mul_left_cancel₀ hs.ne' H
    have h : p j = p i := floor_quantile_strict.injOn (hp j).1 (hp i).1 hq
    simp [c,h]
  have hconst : (∏ j ∈ S, if x j = t then B else 1/|x j-t|^2) = B^S.card := by
    rw [← Finset.prod_const]
    exact Finset.prod_congr rfl (fun j hj ↦ by simp [(Finset.mem_filter.mp hj).2])
  have hrem : (∏ j ∈ T, if x j = t then B else 1/|x j-t|^2) = ∏ j ∈ T, 1/|x j-t|^2 :=
    Finset.prod_congr rfl (fun j hj ↦ by simp [(Finset.mem_filter.mp hj).2])
  change graphLikelihood (-1) s (m,p) < ∏ j, if x j = t then B else 1/|x j-t|^2
  calc
    graphLikelihood (-1) s (m,p) =
        (∏ j ∈ S, weight (-1) (p j)/s)*(∏ j ∈ T, weight (-1) (p j)/s) :=
      (Finset.prod_filter_mul_prod_filter_not _ _ _).symm
    _ = ∏ j ∈ T, c*(weight (-1) (p j)/s) := by
      rw [hcent,Finset.prod_mul_distrib,Finset.prod_const,hcard']
    _ < ∏ j ∈ T, B*(1/|x j-t|^2) := by
      apply Finset.prod_lt_prod_of_nonempty₀ _ _ hT
      · intro j _
        exact mul_pos (floor_density hs (hp i).1 (he i)).1
          (floor_density hs (hp j).1 (he j)).1
      · intro j hj
        have hxj : x j ≠ x i := by rw [hx]; exact (Finset.mem_filter.mp hj).2
        have H := floor_pair hs hxj (hp i).1 (hp j).1 (he i) (he j)
        rw [hx] at H
        rw [hB]
        convert H using 1 <;> ring
    _ = ∏ j, if x j = t then B else 1/|x j-t|^2 := by
      rw [← Finset.prod_filter_mul_prod_filter_not Finset.univ (fun j ↦ x j = t),hconst,hrem,
        Finset.prod_mul_distrib,Finset.prod_const,hcard']

/-- The fitted all-free escape classification. Outer escapes vanish.
At zero scale sub-half atoms vanish, a majority can diverge, and half
atoms have the stated height only at the lower fitted shape endpoint.
The unrestricted shape domain has an unbounded likelihood. -/
theorem all_free_failure {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ∈ Icc (-1 : ℝ) 1, ∀ m (p : Fin n → ℝ),
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ l ∈ Icc (-1 : ℝ) 1,
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ t : ℝ,
      ((2*TLCollapse.multiplicity x t < n) →
        ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
          ∀ l ∈ Icc (-1 : ℝ) 1, ∀ p : Fin n → ℝ,
          (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
      ((n : ℝ) < 2*TLCollapse.multiplicity x t →
        ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
          (-1,(t,p)) ∈ fittedGraph x s ∧ B < fittedLikelihood s (-1,(t,p))) ∧
      ((n : ℝ) = 2*TLCollapse.multiplicity x t →
        let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
        (∀ l₀ ∈ Ioc (-1 : ℝ) 1, ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ,
          ∀ m, |m-t| < δ → ∀ l ≤ 1, |l-l₀| < δ → ∀ p : Fin n → ℝ,
            (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
        (∀ l m s : ℕ → ℝ, ∀ p : ℕ → Fin n → ℝ,
          (∀ j, l j ∈ Icc (-1 : ℝ) 1) → (∀ j, 0 < s j) →
          (∀ j, (m j,p j) ∈ graph x (l j) (s j)) →
          Tendsto l atTop (𝓝 (-1)) → Tendsto m atTop (𝓝 t) → Tendsto s atTop (𝓝 0) →
          ∀ c > B, ∀ᶠ j in atTop, graphLikelihood (l j) (s j) (m j,p j) < c) ∧
        (∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (-1,(t,p s)) ∈ fittedGraph x s) ∧
          Tendsto (fun s ↦ fittedLikelihood s (-1,(t,p s))) (𝓝[>] 0) (𝓝 B)))) ∧
    (∀ B : ℝ, ∃ l > 1, ∃ s > 0, ∃ p : Fin n → ℝ,
      (x i,p) ∈ graph x l s ∧ B < graphLikelihood l s (x i,p)) := by
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  have houter := TL3HeldMu.fitted_outer_escape_zero x hn
  have hpaths := all_free_divergent_paths x i
  refine ⟨houter.1,houter.2,?_,hpaths.2⟩
  intro t
  refine ⟨TL3HeldMu.fitted_subhalf_collapse_zero x t,hpaths.1 t,?_⟩
  intro hk
  refine ⟨TL3HeldMu.fitted_half_away_floor_zero x t hn hk,?_,half_atom_reaches x t hn hk⟩
  intro l m s p hl hs hp hL hM hS c hc
  have ha : ∀ᶠ j in atTop, -l j ∈ Ioc (0 : ℝ) 1 := by
    filter_upwards [hL.eventually (Iio_mem_nhds (by norm_num : (-1 : ℝ) < 0))] with j hj
    exact ⟨neg_pos.mpr hj,by linarith [(hl j).1]⟩
  have hA : Tendsto (fun j ↦ -l j) atTop (𝓝 (1:ℝ)) := by simpa using hL.neg
  have H := TL3HeldLambda.fitted_half_atom_joint_upper x t hk
    (fun j ↦ -l j) m s p ha hs (fun j ↦ by simpa only [neg_neg] using hp j) hA hM hS c hc
  simpa only [neg_neg] using H

private theorem half_location_cutoff {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) {c : ℝ}
    (hc : 0 < c) (hB : (∏ j, if x j=t then weight (-1) (1/2) else 1/|x j-t|^2) ≤ c) :
    ∃ δ > 0, ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ∈ Icc (-1:ℝ) 1, ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s →
        graphLikelihood l s (m,p) < c := by
  classical
  let L := Icc (-1:ℝ) 1
  have ha (v : L) : ∃ δ > 0, ∀ l ∈ L, |l-(v:ℝ)| < δ →
      ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
    rcases v.2.1.eq_or_lt with h | h
    · obtain ⟨δ,hδ,H⟩ := TL3HeldLambda.fitted_half_floor_collar x t hn hk
      refine ⟨δ,hδ,fun l hl hL s hs m hm p hp ↦ ?_⟩
      have ha : -l ≤ 1 := by linarith [hl.1]
      have h' : |-l-1| < δ := by
        rw [show -l-1=-(l-(-1)) by ring,abs_neg,h]
        exact hL
      simpa only [neg_neg] using
        (H (-l) ha h' s hs m hm p (by simpa only [neg_neg] using hp)).trans_le hB
    · obtain ⟨δ,hδ,H⟩ := TL3HeldMu.fitted_half_away_floor_zero x t hn hk v
        ⟨h,v.2.2⟩ c hc
      exact ⟨δ,hδ,fun l hl hL s hs m hm p hp ↦ H s hs m hm l hl.2 hL p hp⟩
  choose d hd hcut using ha
  let U (v : L) := Metric.ball (v : ℝ) (d v)
  have hcover : L ⊆ ⋃ v, U v := fun l hl ↦
    mem_iUnion.mpr ⟨⟨l,hl⟩,Metric.mem_ball_self (hd ⟨l,hl⟩)⟩
  obtain ⟨F,hF⟩ := isCompact_Icc.elim_finite_subcover U (fun _ ↦ Metric.isOpen_ball) hcover
  obtain ⟨δ,hδ,H⟩ : ∃ δ > (0:ℝ), ∀ v ∈ F, δ ≤ d v := by
    by_cases hne : F.Nonempty
    · obtain ⟨v,_,he⟩ := F.exists_min_image d hne
      exact ⟨d v,hd v,he⟩
    · exact ⟨1,zero_lt_one,fun v hv ↦ (hne ⟨v,hv⟩).elim⟩
  refine ⟨δ,hδ,fun s hs m hm l hl p hp ↦ ?_⟩
  obtain ⟨v,hv⟩ := mem_iUnion.mp (hF hl)
  obtain ⟨hv',hlv⟩ := mem_iUnion.mp hv
  exact hcut v l hl (by simpa [U,Real.dist_eq] using hlv)
    s ⟨hs.1,hs.2.trans_le (H v hv')⟩ m (hm.trans_le (H v hv')) p hp

/-- The ordinary positive maximum on the fitted shape interval. -/
def FittedAttains {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s > 0, ∃ m, ∃ p : Fin n → ℝ,
    (m,p) ∈ graph x l s ∧ 0 < graphLikelihood l s (m,p) ∧
      ∀ a ∈ Icc (-1 : ℝ) 1, ∀ t > 0, ∀ u (q : Fin n → ℝ),
        (u,q) ∈ graph x a t → graphLikelihood a t (u,q) ≤ graphLikelihood l s (m,p)

/-- The all-free criterion. At exact half the compact maximum is
compared with the largest half-atom height, with equality included. -/
theorem all_free_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ((∃ t, n < 2*TLCollapse.multiplicity x t) → ¬ FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t < n) → FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t ≤ n) →
      (∃ t, 2*TLCollapse.multiplicity x t = n) →
      let B (t : ℝ) := ∏ j, if x j=t then weight (-1) (1/2) else 1/|x j-t|^2
      ∃ j : Fin n, 2*TLCollapse.multiplicity x (x j) = n ∧
        (∀ t, 2*TLCollapse.multiplicity x t = n → B t ≤ B (x j)) ∧
        ∃ δ > 0, ∃ S M : ℝ, ∃ l ∈ Icc (-1:ℝ) 1, ∃ s ∈ Icc δ S, ∃ m ∈ Icc (-M) M,
          ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
            (∀ a ∈ Icc (-1:ℝ) 1, ∀ t ∈ Icc δ S, ∀ u ∈ Icc (-M) M,
              ∀ v : Fin n → ℝ, (u,v) ∈ graph x a t →
                graphLikelihood a t (u,v) ≤ graphLikelihood l s (m,p)) ∧
            (∀ a ∈ Icc (-1:ℝ) 1, ∀ t > 0, ∀ u (v : Fin n → ℝ),
              (u,v) ∈ graph x a t → (u ∉ Icc (-M) M ∨ t ∉ Icc δ S) →
                graphLikelihood a t (u,v) < B (x j)) ∧
            (FittedAttains x ↔ B (x j) ≤ graphLikelihood l s (m,p))) := by
  classical
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  refine ⟨?_,TL3HeldMu.fitted_subhalf_attains x hn,?_⟩
  · rintro ⟨t,ht⟩ ⟨l,hl,s,hs,m,p,hp,hpos,hm⟩
    obtain ⟨u,hu,q,hq,hgt⟩ := majority_unbounded x t (by exact_mod_cast ht)
      (graphLikelihood l s (m,p)) 1 zero_lt_one
    exact hgt.not_ge (hm (-1) (by norm_num) u hu.1 t q hq)
  · intro hle hhalf B
    have hobs {t : ℝ} (h : 2*TLCollapse.multiplicity x t=n) : ∃ j, x j=t := by
      by_contra! hh
      simp [TLCollapse.multiplicity,hh] at h
      omega
    let J := Finset.univ.filter (fun j : Fin n ↦ 2*TLCollapse.multiplicity x (x j)=n)
    have hJ : J.Nonempty := by
      obtain ⟨t,ht⟩ := hhalf
      obtain ⟨j,hj⟩ := hobs ht
      exact ⟨j,Finset.mem_filter.mpr ⟨Finset.mem_univ j,by rwa [hj]⟩⟩
    obtain ⟨j,hj,hmax⟩ := J.exists_max_image (fun j ↦ B (x j)) hJ
    have hj' : 2*TLCollapse.multiplicity x (x j)=n := (Finset.mem_filter.mp hj).2
    have hmax' (t : ℝ) (ht : 2*TLCollapse.multiplicity x t=n) : B t ≤ B (x j) := by
      obtain ⟨k,hk⟩ := hobs ht
      rw [← hk]
      exact hmax k (Finset.mem_filter.mpr ⟨Finset.mem_univ k,by rwa [hk]⟩)
    have hc : 0 < B (x j) := by
      apply Finset.prod_pos
      intro k _
      split_ifs with h
      · norm_num [weight,rpow_two]
      · have hd := abs_pos.mpr (sub_ne_zero.mpr h)
        positivity
    have hlocal (t : ℝ) : ∃ δ > 0, ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
        ∀ l ∈ Icc (-1:ℝ) 1, ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s →
          graphLikelihood l s (m,p) < B (x j) := by
      rcases (hle t).eq_or_lt with he | he
      · exact half_location_cutoff x t hn (by exact_mod_cast he.symm) hc (hmax' t he)
      · exact TL3HeldMu.fitted_subhalf_collapse_zero x t he (B (x j)) hc
    obtain ⟨p,hp,hpos⟩ := TL3HeldMu.fitted_logistic_witness x i
    obtain ⟨δ,hδ,S,M,l,hl,s,hs,m,hm,q,hq,hV,hmx,hout⟩ :=
      TL3HeldMu.fitted_box_max_of_cutoffs x i hc p hp hpos hlocal
    refine ⟨j,hj',hmax',δ,hδ,S,M,l,hl,s,hs,m,hm,q,hq,hmx,hout,?_⟩
    constructor
    · rintro ⟨a,ha,t,ht,u,v,hv,hpos',hmax⟩
      obtain ⟨r,hr,htend⟩ := half_atom_reaches x (x j) hn (by exact_mod_cast hj'.symm)
      have hval : B (x j) ≤ graphLikelihood a t (u,v) := by
        apply le_of_tendsto htend
        filter_upwards [eventually_mem_nhdsWithin (s := Ioi (0:ℝ))] with z hz
        exact hmax (-1) (by norm_num) z hz (x j) (r z) (hr z hz).2
      have hInM : u ∈ Icc (-M) M := by
        by_contra! H
        exact (hout a ha t ht u v hv (.inl H)).not_ge hval
      have hInS : t ∈ Icc δ S := by
        by_contra! H
        exact (hout a ha t ht u v hv (.inr H)).not_ge hval
      exact hval.trans (hmx a ha t hInS u hInM v hv)
    · intro h
      refine ⟨l,hl,s,hδ.trans_le hs.1,m,q,hq,hpos.trans_le hV,?_⟩
      intro a ha t ht u v hv
      by_cases hu : u ∈ Icc (-M) M
      · by_cases hts : t ∈ Icc δ S
        · exact hmx a ha t hts u hu v hv
        · exact (hout a ha t ht u v hv (.inr hts)).le.trans h
      · exact (hout a ha t ht u v hv (.inl hu)).le.trans h

end UnivariateML.TL3AllFree
end
