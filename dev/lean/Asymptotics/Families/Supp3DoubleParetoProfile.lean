module
public import Asymptotics.Families.DoubleParetoBoundaryContrast
import all Asymptotics.Families.DoubleParetoBoundaryContrast
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
public section
open Real Set
namespace Asymptotics.Supp3DoubleParetoProfile

/-- The limiting held-rate profile is convex between adjacent
edge marks. In particular an interval free of new marks cannot
hide a higher value than its endpoint values. -/
theorem affine_profile_convex {b k d : ℝ} (hb : 0<b) :
    ConvexOn ℝ {v : ℝ | 0≤k*v+d}
      (fun v ↦ b*v-2*sqrt (b*(k*v+d))) := by
  have hD : Convex ℝ {v : ℝ | 0≤k*v+d} := by
    intro x hx y hy a c ha hc hac
    change 0≤k*x+d at hx
    change 0≤k*y+d at hy
    change 0≤k*(a*x+c*y)+d
    rw [show k*(a*x+c*y)+d=a*(k*x+d)+c*(k*y+d) by linear_combination -d*hac]
    exact add_nonneg (mul_nonneg ha hx) (mul_nonneg hc hy)
  refine ⟨hD,?_⟩
  intro x hx y hy a c ha hc hac
  change 0≤k*x+d at hx
  change 0≤k*y+d at hy
  have hX : 0≤b*(k*x+d) := mul_nonneg hb.le hx
  have hY : 0≤b*(k*y+d) := mul_nonneg hb.le hy
  have hZ : 0≤b*(k*(a*x+c*y)+d) := by
    have h := hD hx hy ha hc hac
    exact mul_nonneg hb.le h
  have hs : a*sqrt (b*(k*x+d))+c*sqrt (b*(k*y+d))≤sqrt (b*(k*(a*x+c*y)+d)) := by
    apply (sq_le_sq₀ (by positivity) (sqrt_nonneg _)).mp
    rw [sq_sqrt hZ]
    have hxx := sq_sqrt hX
    have hyy := sq_sqrt hY
    have h := mul_nonneg (mul_nonneg ha hc)
      (sq_nonneg (sqrt (b*(k*x+d))-sqrt (b*(k*y+d))))
    calc
      _ = a*(sqrt (b*(k*x+d)))^2+c*(sqrt (b*(k*y+d)))^2-
          a*c*(sqrt (b*(k*x+d))-sqrt (b*(k*y+d)))^2 := by
        linear_combination (a*(sqrt (b*(k*x+d)))^2+c*(sqrt (b*(k*y+d)))^2)*hac
      _ ≤ _ := by
        rw [hxx,hyy,show b*(k*(a*x+c*y)+d)=a*(b*(k*x+d))+c*(b*(k*y+d)) by linear_combination -b*d*hac]
        linarith only [h]
  simp only [smul_eq_mul]
  nlinarith

open DoubleParetoBoundary

/-- Between successive observed edge marks the integrated count is
linear. Thus the local profiled contrast has an endpoint maximizer
on the entire mark-free interval. -/
theorem knot_interval_max {n : ℕ} (x : Fin n→ℝ) {b A B v : ℝ}
    (hb : 0<b) (hv : v∈Icc A B)
    (hgap : ∀ i, (n:ℝ)*x i≤A ∨ B≤(n:ℝ)*x i) :
    b*v-2*sqrt (b*edgeSum x v)≤
      max (b*A-2*sqrt (b*edgeSum x A)) (b*B-2*sqrt (b*edgeSum x B)) := by
  let S := Finset.univ.filter (fun i : Fin n ↦ (n:ℝ)*x i≤A)
  let k : ℝ := S.card
  let d : ℝ := -∑ i∈S,(n:ℝ)*x i
  have hE (u : ℝ) (hu : u∈Icc A B) : edgeSum x u=k*u+d := by
    unfold edgeSum
    have he (i : Fin n) : max (u-(n:ℝ)*x i) 0 =
        if i∈S then u-(n:ℝ)*x i else 0 := by
      by_cases hi : i∈S
      · have h : (n:ℝ)*x i≤A := (Finset.mem_filter.mp hi).2
        rw [if_pos hi,max_eq_left (sub_nonneg.mpr (h.trans hu.1))]
      · have h : ¬(n:ℝ)*x i≤A := by
          intro h
          exact hi (Finset.mem_filter.mpr ⟨Finset.mem_univ _,h⟩)
        have hh := (hgap i).resolve_left h
        rw [if_neg hi,max_eq_right (sub_nonpos.mpr (hu.2.trans hh))]
    simp_rw [he]
    rw [←Finset.sum_filter]
    have hS : Finset.filter (fun i : Fin n ↦ i∈S) Finset.univ=S := by ext i; simp
    rw [hS,Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul]
    dsimp [k,d]
    ring
  have hAB : A≤B := hv.1.trans hv.2
  have hA : A∈Icc A B := ⟨le_rfl,hAB⟩
  have hB : B∈Icc A B := ⟨hAB,le_rfl⟩
  have hm (u : ℝ) (hu : u∈Icc A B) : 0≤k*u+d := by
    rw [←hE u hu]
    exact Finset.sum_nonneg fun i _ ↦ le_max_right _ _
  by_cases h : A=B
  · have hv' : v=A := le_antisymm (h ▸ hv.2) hv.1
    rw [hv']
    exact le_max_left _ _
  have hlt : A<B := lt_of_le_of_ne hAB h
  let a := (B-v)/(B-A)
  let c := (v-A)/(B-A)
  have ha : 0≤a := div_nonneg (sub_nonneg.mpr hv.2) (sub_nonneg.mpr hAB)
  have hc : 0≤c := div_nonneg (sub_nonneg.mpr hv.1) (sub_nonneg.mpr hAB)
  have hac : a+c=1 := by dsimp [a,c]; field_simp [sub_ne_zero.mpr (Ne.symm h)]; ring
  have hvac : a*A+c*B=v := by dsimp [a,c]; field_simp [sub_ne_zero.mpr (Ne.symm h)]; ring
  have hh := (affine_profile_convex (k:=k) (d:=d) hb).2 (hm A hA) (hm B hB) ha hc hac
  simp only [smul_eq_mul,hvac] at hh
  rw [hE v hv,hE A hA,hE B hB]
  refine hh.trans ?_
  let F := fun u : ℝ ↦ b*u-2*sqrt (b*(k*u+d))
  change a*F A+c*F B≤max (F A) (F B)
  calc
    _ ≤ a*max (F A) (F B)+c*max (F A) (F B) :=
      add_le_add (mul_le_mul_of_nonneg_left (le_max_left _ _) ha)
        (mul_le_mul_of_nonneg_left (le_max_right _ _) hc)
    _ = _ := by rw [←add_mul,hac,one_mul]

#print axioms knot_interval_max
#print axioms affine_profile_convex
end Asymptotics.Supp3DoubleParetoProfile
