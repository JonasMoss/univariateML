module

public import Asymptotics.Families.GandhZeroDisplacement

/-!
# Sample comparison for the one-sided Tukey family

The same cubic envelope controls the summed Taylor error and guarantees
support clearance at root-n trial points. The competing estimate needs
only consistency, since it uses the one-sided upper bound.

## Deviations

The deterministic hypotheses bound four empirical moments and assume
positive likelihood at the competing point.
-/

@[expose] public section

open Set Real MeasureTheory RealInnerProductSpace
open Asymptotics.GQuantileWald Asymptotics.GandhZeroModel Asymptotics.GandhZeroScore
open Asymptotics.GandhZeroMoments Asymptotics.GandhZeroExpansion
open Asymptotics.GandhZeroDisplacement Asymptotics.GandhZeroConsistency

namespace Asymptotics.GandhZeroTaylor

noncomputable section

variable {d n : ℕ} {g δ M : ℝ} {p : V} {e : EuclideanSpace ℝ (Fin d) →L[ℝ] V}
local notation "E" => EuclideanSpace ℝ (Fin d)

def total (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : Fin n → ℝ) (a : E) :=
  ∑ i, (log (pdf g (x i) (p + e a)) - log (pdf g (x i) p))

def approx (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : Fin n → ℝ) (a : E) :=
  ⟪∑ i, score g p e (x i), a⟫ -
    (n:ℝ) * info g ⟪U g p e, a⟫ ⟪V₁ p e, a⟫ / 2

def fluct (z : Fin n → ℝ) (F : ℝ → ℝ) (m : ℝ) := |(∑ i, F (z i)) - n*m|

structure Good (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : Fin n → ℝ) (δ M : ℝ) : Prop where
  pos : ∀ i, 0 < pdf g (x i) p
  env : ∑ i, envelope g (K g p e) (Z g p (x i)) ≤ n*M
  fa : fluct (Z g p ∘ x) (A g) ((1 + (g⁻¹)^2) * mg (-2*g)) ≤ n*δ
  fb : fluct (Z g p ∘ x) (B g) (-2 * (g⁻¹)^2 * mg (-g)) ≤ n*δ
  fc : fluct (Z g p ∘ x) (C g) ((g⁻¹)^2) ≤ n*δ

variable {x : Fin n → ℝ} {a : EuclideanSpace ℝ (Fin d)}

private theorem qerr (h : Good g p e x δ M) (hδ : 0 ≤ δ) (a : E) :
    let u := ⟪U g p e, a⟫
    let v := ⟪V₁ p e, a⟫
    |(∑ i, quadratic g (Z g p (x i)) (W g (Z g p (x i))*u) v) -
      n * info g u v| ≤ 3 * (n*δ) * (K g p e * ‖a‖)^2 := by
  intro u v
  let w := K g p e * ‖a‖
  have hu : |u| ≤ w := (abs_real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right
    (by unfold K; linarith [norm_nonneg (V₁ p e)]) (norm_nonneg _))
  have hv : |v| ≤ w := (directions g 0 p e a).2.2
  have hw : 0 ≤ w := (abs_nonneg _).trans hu
  let z := Z g p ∘ x
  let c₁ := (∑ i, A g (z i)) - n * ((1 + (g⁻¹)^2) * mg (-2*g))
  let c₂ := (∑ i, B g (z i)) - n * (-2 * (g⁻¹)^2 * mg (-g))
  let c₃ := (∑ i, C g (z i)) - n * (g⁻¹)^2
  have aux (c t : ℝ) (hc : |c| ≤ n*δ) (ht : |t| ≤ w^2) :
      |c*t| ≤ n*δ*w^2 := by
    rw [abs_mul]
    exact mul_le_mul hc ht (abs_nonneg _) (by positivity)
  have h1 := aux c₁ (u^2) h.fa (by rw [abs_pow]; exact pow_le_pow_left₀ (abs_nonneg _) hu 2)
  have h2 := aux c₂ (u*v) h.fb (by
    rw [abs_mul,pow_two]; exact mul_le_mul hu hv (abs_nonneg _) hw)
  have h3 := aux c₃ (v^2) h.fc (by rw [abs_pow]; exact pow_le_pow_left₀ (abs_nonneg _) hv 2)
  have he : (∑ i, quadratic g (Z g p (x i)) (W g (Z g p (x i))*u) v) -
      n * info g u v = c₁ * u^2 + c₂ * (u*v) + c₃ * v^2 := by
    simp only [quadratic_eq,Finset.sum_add_distrib,← Finset.sum_mul,c₁,c₂,c₃,z,
      Function.comp_apply,info]
    ring
  rw [he]
  change _ ≤ 3 * (n*δ) * w^2
  linarith [abs_add_le (c₁*u^2) (c₂*(u*v)),abs_add_le (c₁*u^2 + c₂*(u*v)) (c₃*v^2)]

def safe (g : ℝ) (p : V) (e : E →L[ℝ] V) (x : Fin n → ℝ) (a : E) :=
  ∀ i, rad g (K g p e) (Z g p (x i)) * ‖a‖ ≤ 1 / 2

theorem compare (h : Good g p e x δ M) (hg : g ≠ 0) (hp : p ∈ D) (hδ : 0 ≤ δ)
    (hq : p + e a ∈ D) (hx : ∀ i, 0 < pdf g (x i) (p + e a)) (s : ℝ)
    (hs : K g p e * ‖a‖ ≤ 1 / 2 ∧ s = 1 ∨ safe g p e x a ∧ s = -1) :
    s*(total g p e x a - approx g p e x a) ≤
      (M * ‖a‖ + 2*δ * (K g p e)^2) * (n * ‖a‖^2) := by
  let z := Z g p ∘ x
  let u := ⟪U g p e, a⟫
  let v := ⟪V₁ p e, a⟫
  let Q (i : Fin n) := quadratic g (z i) (W g (z i)*u) v
  let D (i : Fin n) := log (pdf g (x i) (p + e a)) - log (pdf g (x i) p)
  have haux (i : Fin n) : s*(D i - ⟪score g p e (x i), a⟫ + Q i/2) ≤
      envelope g (K g p e) (z i) * ‖a‖^3 := by
    unfold D Q
    rw [difference hg hp (h.pos i) hq (hx i),project]
    have he : envelope g (K g p e) (z i) * ‖a‖^3 =
        cost g (z i) * (rad g (K g p e) (z i) * ‖a‖)^3 := by
      rw [envelope,rad,mul_pow _ ‖a‖,mul_assoc]
    rw [he]
    obtain ⟨h1,h2,h3⟩ := directions g (z i) p e a
    rcases hs with ⟨hv,rfl⟩|⟨ht,rfl⟩
    · rw [one_mul]
      exact upper hg h1 h2 (h3.trans hv)
    · rw [neg_one_mul]
      exact (neg_le_abs _).trans (small h1 h2 (ht i))
  have ht := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ haux i
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    ← Finset.sum_mul,← Finset.sum_div,← sum_inner] at ht
  have hb : ∑ i, envelope g (K g p e) (z i) ≤ n*M := h.env
  have hu := ht.trans (mul_le_mul_of_nonneg_right hb (by positivity))
  have hv := qerr h hδ a
  have hq' : |(∑ i, Q i) - n * info g u v| ≤ 3 * (n*δ) * (K g p e * ‖a‖)^2 := hv
  have hw : 0 ≤ (n:ℝ)*δ * (K g p e * ‖a‖)^2 := by positivity
  change s*((∑ i, D i) -
    (⟪∑ i, score g p e (x i), a⟫ - n * info g u v/2)) ≤ _
  rcases hs with ⟨_,rfl⟩|⟨_,rfl⟩
  · linarith only [hu,(abs_le.mp hq').1,hw]
  · linarith only [hu,(abs_le.mp hq').2,hw]

theorem clearance (h : Good g p e x δ M) (hM : 0 ≤ M) {R : ℝ}
    (hr : n * ‖a‖^2 ≤ R^2) (hs : M * R^2 * ‖a‖ ≤ 1 / 8) :
    safe g p e x a := by
  intro i
  let z := Z g p (x i)
  let r := rad g (K g p e) z
  have h0 : 0 < r := rad_pos g z p e
  have he : r^3 ≤ envelope g (K g p e) z := by
    apply le_mul_of_one_le_left (by positivity : 0 ≤ r^3)
    unfold cost
    linarith [sq_nonneg g,sq_nonneg z,sq_nonneg (g⁻¹)]
  have hn (j : Fin n) : 0 ≤ envelope g (K g p e) (Z g p (x j)) := by
    unfold envelope cost K W
    positivity
  have hb : r^3 ≤ n*M := he.trans
    ((Finset.single_le_sum (fun j _ ↦ hn j) (Finset.mem_univ i)).trans h.env)
  change r * ‖a‖ ≤ _
  apply (pow_le_pow_iff_left₀ (by positivity) (by norm_num) (by decide : (3:ℕ) ≠ 0)).mp
  rw [mul_pow]
  linarith only [mul_le_mul_of_nonneg_right hb (pow_nonneg (norm_nonneg a) 3),
    mul_le_mul_of_nonneg_right hr (mul_nonneg hM (norm_nonneg a)),hs]

theorem product (h : Good g p e x δ M) (hg : g ≠ 0) (hp : p ∈ D)
    (hn : 0 < n) {b : E} (hs : safe g p e x b)
    (hq : p + e a ∈ D)
    (hm : ∀ c : E, p + e c ∈ D → lik g x (p + e c) ≤ lik g x (p + e a)) :
    (∀ i, 0 < pdf g (x i) (p + e a)) ∧ p + e b ∈ D ∧
      (∀ i, 0 < pdf g (x i) (p + e b)) ∧ total g p e x b ≤ total g p e x a := by
  have hb (i : Fin n) := feasible hg hp (h.pos i) (hs i)
  have hb' := (hb ⟨0,hn⟩).1
  have hu := hm b hb'
  have hpos : 0 < lik g x (p + e b) := Finset.prod_pos fun i _ ↦ (hb i).2
  have ha (i : Fin n) : 0 < pdf g (x i) (p + e a) := by
    refine lt_of_le_of_ne (nn g _ hq) ?_
    intro he
    exact (hpos.trans_le hu).ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)
  refine ⟨ha,hb',fun i ↦ (hb i).2,?_⟩
  have hh := log_le_log hpos hu
  rw [lik,lik,Real.log_prod (fun i _ ↦ (hb i).2.ne'),
    Real.log_prod (fun i _ ↦ (ha i).ne')] at hh
  rw [total,total,Finset.sum_sub_distrib,Finset.sum_sub_distrib]
  exact sub_le_sub hh le_rfl

end
end Asymptotics.GandhZeroTaylor
end
