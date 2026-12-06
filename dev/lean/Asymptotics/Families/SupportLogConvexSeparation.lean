module

public import Asymptotics.Families.LocalRootExtended
import Mathlib.Analysis.Convex.Function

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal
namespace Asymptotics.SupportLogConvexSeparation

/-- Three separated windows witness the incompatibility of a strictly
log-convex truth with every log-concave candidate. The windows and tolerance
depend only on the truth, not on the candidate. -/
theorem three_windows {f : ℝ→ℝ} (hf : ContinuousOn f (Ioi 0))
    (hcv : StrictConvexOn ℝ (Ioi 0) f) :
    ∃ r∈Ioo (0:ℝ) (1/4),∃ ε>0,∀ g : ℝ→ℝ, ConcaveOn ℝ (Ioi 0) g →
      (∀ x∈Ioo (1-r) (1+r), ε≤|g x-f x|) ∨
      (∀ x∈Ioo (2-r) (2+r), ε≤|g x-f x|) ∨
      (∀ x∈Ioo (3-r) (3+r), ε≤|g x-f x|) := by
  let G (v : ℝ×ℝ×ℝ) := (v.2.2-v.2.1)/(v.2.2-v.1)*f v.1+
    (v.2.1-v.1)/(v.2.2-v.1)*f v.2.2-f v.2.1
  let v₀ : ℝ×ℝ×ℝ := (1,2,3)
  have hG : 0<G v₀ := by
    have H := hcv.2 (show (1:ℝ)∈Ioi 0 by norm_num) (show (3:ℝ)∈Ioi 0 by norm_num)
      (by norm_num : (1:ℝ)≠3) (show (0:ℝ)<1/2 by norm_num) (show (0:ℝ)<1/2 by norm_num)
      (show (1/2:ℝ)+1/2=1 by norm_num)
    norm_num [smul_eq_mul] at H
    dsimp [G,v₀]
    norm_num
    linarith
  have h1 : ContinuousAt f (1:ℝ) := (hf _ (by norm_num)).continuousAt (Ioi_mem_nhds (by norm_num))
  have h2 : ContinuousAt f (2:ℝ) := (hf _ (by norm_num)).continuousAt (Ioi_mem_nhds (by norm_num))
  have h3 : ContinuousAt f (3:ℝ) := (hf _ (by norm_num)).continuousAt (Ioi_mem_nhds (by norm_num))
  have hGcont : ContinuousAt G v₀ := by
    unfold G
    fun_prop (disch := first | exact h1 | exact h2 | exact h3 | norm_num [v₀])
  obtain ⟨R,hR,hball⟩ := Metric.mem_nhds_iff.mp (hGcont.tendsto (Ioi_mem_nhds (half_lt_self hG)))
  let r := min (R/2) (1/8)
  have hr : 0<r := lt_min (half_pos hR) (by norm_num)
  have hr4 : r<1/4 := (min_le_right _ _).trans_lt (by norm_num)
  let ε := G v₀/4
  refine ⟨r,⟨hr,hr4⟩,ε,by positivity,?_⟩
  intro g hg
  by_contra! h
  obtain ⟨⟨x,hx,hx'⟩,⟨y,hy,hy'⟩,⟨z,hz,hz'⟩⟩ := h
  have hx0 : 0<x := by linarith [hx.1]
  have hxz : x<z := by linarith [hx.2,hz.1]
  have hxy : x<y := by linarith [hx.2,hy.1]
  have hyz : y<z := by linarith [hy.2,hz.1]
  let a := (z-y)/(z-x)
  let b := (y-x)/(z-x)
  have ha : 0<a := div_pos (sub_pos.mpr hyz) (sub_pos.mpr hxz)
  have hb : 0<b := div_pos (sub_pos.mpr hxy) (sub_pos.mpr hxz)
  have hab : a+b=1 := by dsimp [a,b]; field_simp; ring
  have hcomb : a*x+b*z=y := by dsimp [a,b]; field_simp; ring
  have hconc := hg.2 hx0 (show z∈Ioi 0 by change 0<z; linarith) ha.le hb.le hab
  simp only [smul_eq_mul,hcomb] at hconc
  have hdist : dist (x,y,z) v₀<R := by
    have hrR : r<R := (min_le_left _ _).trans_lt (by linarith)
    simp only [v₀,Prod.dist_eq,Real.dist_eq,max_lt_iff,abs_lt]
    constructor
    · constructor <;> linarith [hx.1,hx.2]
    · constructor
      · constructor <;> linarith [hy.1,hy.2]
      · constructor <;> linarith [hz.1,hz.2]
  have hgap : G v₀/2<G (x,y,z) := hball hdist
  change G v₀/2<a*f x+b*f z-f y at hgap
  have Hx := (abs_lt.mp hx').1
  have Hz := (abs_lt.mp hz').1
  have Hy := (abs_lt.mp hy').2
  have H1 := mul_lt_mul_of_pos_left Hx ha
  have H2 := mul_lt_mul_of_pos_left Hz hb
  have H3 : a*ε+b*ε=ε := by rw [← add_mul,hab,one_mul]
  dsimp [ε] at H3 H1 H2 Hy
  linarith

/-- A uniform Hellinger affinity gap, not merely pairwise identifiability. -/
theorem uniform_affinity_gap {f : ℝ→ℝ} (hf : ContinuousOn f (Ioi 0))
    (hcv : StrictConvexOn ℝ (Ioi 0) f) (ν : Measure ℝ) [IsProbabilityMeasure ν]
    (hPos : ∀ a b : ℝ,0<a → a<b → 0<ν (Ioo a b)) :
    ∃ η>0,∀ g : ℝ→ℝ,ConcaveOn ℝ (Ioi 0) g →
      ∀ R : ℝ→ℝ, (∀ x>0,R x=exp ((g x-f x)/2)) →
      Integrable R ν → Integrable (fun x ↦ R x^2) ν →
      (∫ x,R x^2 ∂ν)≤1 → (∫ x,R x ∂ν)≤1-η := by
  obtain ⟨r,hr,ε,hε,hW⟩ := three_windows hf hcv
  let A (c : ℝ) := Ioo (c-r) (c+r)
  let m := min (ν.real (A 1)) (min (ν.real (A 2)) (ν.real (A 3)))
  have hp (c : ℝ) (hc : 1≤c) : 0<ν.real (A c) := by
    apply ENNReal.toReal_pos _ (measure_ne_top _ _)
    exact (hPos (c-r) (c+r) (by linarith [hr.2]) (by linarith [hr.1])).ne'
  have hm : 0<m := lt_min (hp 1 (by norm_num)) (lt_min (hp 2 (by norm_num)) (hp 3 (by norm_num)))
  let d := min (1-exp (-ε/2)) (exp (ε/2)-1)
  have hd : 0<d := lt_min (sub_pos.mpr (exp_lt_one_iff.mpr (by linarith)))
    (sub_pos.mpr (one_lt_exp_iff.mpr (by linarith)))
  refine ⟨d^2*m/2,by positivity,?_⟩
  intro g hg R hR hi hi₂ hn
  have H (x : ℝ) (hx : 0<x) (he : ε≤|g x-f x|) : d^2≤(R x-1)^2 := by
    rw [hR x hx]
    rcases le_or_gt 0 (g x-f x) with h|h
    · rw [abs_of_nonneg h] at he
      have h' : exp (ε/2)≤exp ((g x-f x)/2) := exp_le_exp.mpr (by linarith)
      have hd' : d≤exp ((g x-f x)/2)-1 := (min_le_right _ _).trans (by linarith)
      nlinarith [mul_nonneg (sub_nonneg.mpr hd') (show 0≤exp ((g x-f x)/2)-1+d by linarith)]
    · rw [abs_of_neg h] at he
      have h' : exp ((g x-f x)/2)≤exp (-ε/2) := exp_le_exp.mpr (by linarith)
      have hd' : d≤1-exp ((g x-f x)/2) := (min_le_left _ _).trans (by linarith)
      nlinarith [mul_nonneg (sub_nonneg.mpr hd') (show 0≤1-exp ((g x-f x)/2)+d by linarith)]
  have hsq : Integrable (fun x ↦ (R x-1)^2) ν := by
    refine ((hi₂.sub (hi.const_mul 2)).add (integrable_const 1)).congr
      (ae_of_all _ fun x ↦ ?_)
    change R x^2-2*R x+1=(R x-1)^2
    ring
  have hL (c : ℝ) (hc : 1≤c) (hm' : m≤ν.real (A c))
      (hbad : ∀ x∈A c,ε≤|g x-f x|) : d^2*m≤∫ x,(R x-1)^2 ∂ν := by
    have hI : (∫ x in A c,d^2 ∂ν)≤(∫ x in A c,(R x-1)^2 ∂ν) :=
      setIntegral_mono_on (integrableOn_const (measure_ne_top _ _)) hsq.integrableOn measurableSet_Ioo
        (fun x hx ↦ H x (by have hx' := hx.1; change c-r<x at hx'; linarith [hr.2]) (hbad x hx))
    rw [setIntegral_const,smul_eq_mul] at hI
    rw [mul_comm (d^2) m]; exact (mul_le_mul_of_nonneg_right hm' (sq_nonneg d)).trans
      (hI.trans (setIntegral_le_integral hsq (ae_of_all _ fun _ ↦ sq_nonneg _)))
  have hgap : d^2*m≤∫ x,(R x-1)^2 ∂ν := by
    rcases hW g hg with h|h|h
    · exact hL 1 (by norm_num) (min_le_left _ _) h
    · exact hL 2 (by norm_num) ((min_le_right _ _).trans (min_le_left _ _)) h
    · exact hL 3 (by norm_num) ((min_le_right _ _).trans (min_le_right _ _)) h
  have he (x : ℝ) : (R x-1)^2=R x^2-2*R x+1 := by ring
  simp_rw [he] at hgap
  have hA := integral_add (hi₂.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
  change (∫ x,R x^2-2*R x+1 ∂ν) = _ at hA
  rw [hA] at hgap
  have hB := integral_sub hi₂ (hi.const_mul 2)
  change (∫ x,R x^2-2*R x ∂ν) = _ at hB
  change d^2*m≤(∫ x,R x^2-2*R x ∂ν)+(∫ _ : ℝ,(1:ℝ) ∂ν) at hgap
  rw [hB] at hgap
  change d^2*m≤((∫ x,R x^2 ∂ν)-(∫ x,2*R x ∂ν))+(∫ _ : ℝ,(1:ℝ) ∂ν) at hgap
  rw [integral_const_mul] at hgap
  simp only [integral_const,probReal_univ,one_smul] at hgap
  linarith

end Asymptotics.SupportLogConvexSeparation
