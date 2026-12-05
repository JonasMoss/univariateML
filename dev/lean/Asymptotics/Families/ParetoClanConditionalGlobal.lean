module

public import Asymptotics.Families.ParetoClanConditionalFit
public import Asymptotics.Families.GB2HeldBetaShapes
import all UnivariateML.Family.Beta
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.ParetoClanConditionalGlobal
open ParetoClanEdgeScore ParetoClanMixed ParetoClanCriticalJoint ParetoClanConditionalFit
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

def domain (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) : Set F :=
  {v | scaledNuisance p e n v∈GB2.domain}

theorem held_eq (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) (v : F) {i : Fin 4}
    (hi : i∉range e) : scaledNuisance p e n v i=p i := by
  change p i+(sqrt (n:ℝ))⁻¹*(Held.includeCoordinates e v i)=p i
  rw [Held.includeCoordinates_held e v hi,mul_zero,add_zero]

/-- Lift an ambient point on the held slice to the root-n coordinate. -/
noncomputable def lift (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) (q : V) : F :=
  sqrt (n:ℝ)•(Held.includeCoordinates e).adjoint (q-p)

theorem lift_continuous (p : V) (e : Fin k ↪ Fin 4) (n : ℕ) :
    Continuous (lift p e n) := by unfold lift; fun_prop

theorem scaled_lift (p : V) (e : Fin k ↪ Fin 4) {n : ℕ} (hn : 0<n) (q : V)
    (hq : ∀ i∉range e,q i=p i) : scaledNuisance p e n (lift p e n q)=q := by
  have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : (0:ℝ)<n)).ne'
  ext i
  by_cases hi : i∈range e
  · obtain ⟨j,rfl⟩ := hi
    change p (e j)+(sqrt (n:ℝ))⁻¹*(Held.includeCoordinates e (lift p e n q) (e j))=q (e j)
    rw [Held.includeCoordinates_free]
    change p (e j)+(sqrt (n:ℝ))⁻¹*(sqrt (n:ℝ)*((Held.includeCoordinates e).adjoint (q-p) j))=q (e j)
    rw [Held.includeCoordinates_adjoint_apply]
    change p (e j)+(sqrt (n:ℝ))⁻¹*(sqrt (n:ℝ)*(q (e j)-p (e j)))=q (e j)
    field_simp
    ring
  · rw [held_eq p e n _ hi,hq i hi]

theorem lift_scaled (p : V) (e : Fin k ↪ Fin 4) {n : ℕ} (hn : 0<n) (v : F) :
    lift p e n (scaledNuisance p e n v)=v := by
  have hs := (sqrt_pos.mpr (Nat.cast_pos.mpr hn : (0:ℝ)<n)).ne'
  ext j
  change sqrt (n:ℝ)*((Held.includeCoordinates e).adjoint (scaledNuisance p e n v-p) j)=v j
  rw [Held.includeCoordinates_adjoint_apply]
  change sqrt (n:ℝ)*(p (e j)+(sqrt (n:ℝ))⁻¹*Held.includeCoordinates e v (e j)-p (e j))=v j
  rw [Held.includeCoordinates_free]
  field_simp
  <;> ring

/-- Geodesic in inverse-scale/location coordinates when both beta
shapes are held. Its power and power-times-log-scale are affine. -/
noncomputable def powerPath (x y : V) (t : ℝ) : V :=
  let a := (1-t)*x 0+t*y 0
  WithLp.toLp 2 ![a,x 1,x 2,exp (((1-t)*(x 0*log (x 3))+t*(y 0*log (y 3)))/a)]

theorem powerPath_zero {x y : V} (hx : x∈GB2.domain) : powerPath x y 0=x := by
  ext i
  fin_cases i <;> simp [powerPath, hx.1.ne', exp_log hx.2.2.2]

theorem powerPath_continuousAt {x y : V} (hx : x∈GB2.domain) :
    ContinuousAt (powerPath x y) 0 := by
  unfold powerPath
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> fun_prop (disch := simp [hx.1.ne'])

theorem affine_pos {x y t : ℝ} (hx : 0<x) (hy : 0<y) (ht : t∈Icc (0:ℝ) 1) :
    0<(1-t)*x+t*y := by
  rcases eq_or_lt_of_le ht.1 with h | h
  · subst t; simpa using hx
  · exact add_pos_of_nonneg_of_pos (mul_nonneg (by linarith [ht.2]) hx.le) (mul_pos h hy)

theorem powerPath_domain {x y : V} (hx : x∈GB2.domain) (hy : y∈GB2.domain)
    {t : ℝ} (ht : t∈Icc (0:ℝ) 1) : powerPath x y t∈GB2.domain :=
  ⟨affine_pos hx.1 hy.1 ht,hx.2.1,hx.2.2.1,exp_pos _⟩

theorem powerPath_held {x y : V} (hx : x∈GB2.domain) (hy : y∈GB2.domain)
    {t : ℝ} (ht : t∈Icc (0:ℝ) 1) {i : Fin 4} (h : x i=y i) :
    powerPath x y t i=x i := by
  fin_cases i
  · change (1-t)*x 0+t*y 0=x 0
    change x 0=y 0 at h
    rw [← h]; ring
  · rfl
  · rfl
  · change exp (((1-t)*(x 0*log (x 3))+t*(y 0*log (y 3)))/((1-t)*x 0+t*y 0))=x 3
    change x 3=y 3 at h
    rw [← h]
    have he : ((1-t)*(x 0*log (x 3))+t*(y 0*log (x 3)))/((1-t)*x 0+t*y 0)=log (x 3) := by
      field_simp [(affine_pos hx.1 hy.1 ht).ne']
    rw [he,exp_log hx.2.2.2]

theorem powerPath_concave {x y : V} (hx : x∈GB2.domain) (hy : y∈GB2.domain)
    (h1 : x 1=y 1) (h2 : x 2=y 2) {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    (1-t)*GB2.logDensity z x+t*GB2.logDensity z y≤GB2.logDensity z (powerPath x y t) := by
  let a := (1-t)*x 0+t*y 0
  have ha : 0<a := affine_pos hx.1 hy.1 ht
  have hc := (GB2.HeldBetaShapes.convex_loss hx.2.1 hx.2.2.1).convexOn.2
    (x:=x 0*(z-log (x 3))) (y:=y 0*(z-log (y 3))) (mem_univ _) (mem_univ _)
    (show 0≤1-t by linarith [ht.2]) ht.1 (show 1-t+t=1 by ring)
  have hl := strictConcaveOn_log_Ioi.concaveOn.2
    (x:=x 0) (y:=y 0) hx.1 hy.1 (show 0≤1-t by linarith [ht.2]) ht.1
    (show 1-t+t=1 by ring)
  simp only [smul_eq_mul] at hc hl
  have hform (q : V) (hq1 : q 1=x 1) (hq2 : q 2=x 2) :
      GB2.logDensity z q=log (q 0)-GB2.HeldBetaShapes.loss (x 1) (x 2) (q 0*(z-log (q 3))) := by
    rw [GB2.logDensity,GB2LogLaw.logDensity_eq,GB2.HeldBetaShapes.loss_eq,hq1,hq2]
    ring
  rw [hform x rfl rfl,hform y h1.symm h2.symm,hform (powerPath x y t) rfl rfl]
  have hz : (powerPath x y t) 0*(z-log ((powerPath x y t) 3)) =
      (1-t)*(x 0*(z-log (x 3)))+t*(y 0*(z-log (y 3))) := by
    change a*(z-log (exp (((1-t)*(x 0*log (x 3))+t*(y 0*log (y 3)))/a)))=_
    rw [log_exp]
    field_simp [ha.ne']
    dsimp [a]
    ring
  rw [hz]
  change _ ≤ log a-_
  linarith [hc,hl]

/-- Straight-line concavity when power and scale are both held. -/
theorem shapePath_concave {x y : V} (hx : x∈GB2.domain) (hy : y∈GB2.domain)
    (h0 : x 0=y 0) (h3 : x 3=y 3) {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    (1-t)*GB2.logDensity z x+t*GB2.logDensity z y≤GB2.logDensity z ((1-t)•x+t•y) := by
  have hc := UnivariateML.Beta.logBeta_strictConvex.convexOn.2
    (x:=(x 1,x 2)) (y:=(y 1,y 2)) ⟨hx.2.1,hx.2.2.1⟩ ⟨hy.2.1,hy.2.2.1⟩
    (show 0≤1-t by linarith [ht.2]) ht.1 (show 1-t+t=1 by ring)
  change UnivariateML.Beta.logBeta ((1-t)*x 1+t*y 1,(1-t)*x 2+t*y 2)≤
    (1-t)*UnivariateML.Beta.logBeta (x 1,x 2)+t*UnivariateML.Beta.logBeta (y 1,y 2) at hc
  have he (i : Fin 4) : ((1-t)•x+t•y) i=(1-t)*x i+t*y i := rfl
  simp only [GB2.logDensity,GB2LogLaw.logDensity_eq,he]
  rw [← h0,← h3,show (1-t)*x 0+t*x 0=x 0 by ring,show (1-t)*x 3+t*x 3=x 3 by ring]
  linarith



/-- Any local maximum of the deleted-sample likelihood on a held
beta-shape slice or a held power-and-scale slice is a global maximum.
These are two different convex charts, both respecting every further hold. -/
theorem local_max_global {p : V} (e : Fin k ↪ Fin 4) {n : ℕ} (hn : 0<n)
    (hmask : (1:Fin 4)∉range e ∧ (2:Fin 4)∉range e ∨
      (0:Fin 4)∉range e ∧ (3:Fin 4)∉range e)
    (d : Fin n→ℝ) (j : Fin n) (m : ℝ) (hstrict : ∀ i,i≠j → m<d i)
    (v : F) (hv : v∈domain p e n)
    (hmax : IsLocalMax (fun u : F ↦ ∑ i ∈ Finset.univ.erase j,
      log (ParetoClanMoving.density m (scaledNuisance p e n u 3) (scaledNuisance p e n u 0)
        (scaledNuisance p e n u 1) (scaledNuisance p e n u 2) (d i))) v) :
    IsMaxOn (fun u : F ↦ ∑ i ∈ Finset.univ.erase j,
      log (ParetoClanMoving.density m (scaledNuisance p e n u 3) (scaledNuisance p e n u 0)
        (scaledNuisance p e n u 1) (scaledNuisance p e n u 2) (d i))) (domain p e n) v := by
  let L (q : V) := ∑ i ∈ Finset.univ.erase j,GB2.logDensity (log (d i-m)) q
  let J (u : F) := ∑ i ∈ Finset.univ.erase j,
    log (ParetoClanMoving.density m (scaledNuisance p e n u 3) (scaledNuisance p e n u 0)
      (scaledNuisance p e n u 1) (scaledNuisance p e n u 2) (d i))
  have he (u : F) : J u=L (scaledNuisance p e n u)-∑ i ∈ Finset.univ.erase j,log (d i-m) := by
    unfold J L
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    rw [ParetoClanMoving.density,ite_eq_left (hstrict i (Finset.mem_erase.mp hi).1),log_exp]
    rfl
  intro u hu
  change J u≤J v
  by_contra! hbad
  let x := scaledNuisance p e n v
  let y := scaledNuisance p e n u
  have hx : x∈GB2.domain := hv
  have hy : y∈GB2.domain := hu
  have hheld (i : Fin 4) (hi : i∉range e) : x i=y i := by
    rw [show x i=p i from held_eq p e n v hi,show y i=p i from held_eq p e n u hi]
  have hpath : ∃ g : ℝ→V, ContinuousAt g 0 ∧ g 0=x ∧
      (∀ t∈Icc (0:ℝ) 1,∀ i∉range e,g t i=p i) ∧
      (∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,(1-t)*GB2.logDensity z x+t*GB2.logDensity z y≤GB2.logDensity z (g t)) := by
    rcases hmask with hm|hm
    · refine ⟨powerPath x y,powerPath_continuousAt hx,powerPath_zero hx,?_,?_⟩
      · intro t ht i hi
        rw [powerPath_held hx hy ht (hheld i hi)]
        exact held_eq p e n v hi
      · exact fun t ht z ↦ powerPath_concave hx hy (hheld 1 hm.1) (hheld 2 hm.2) ht z
    · refine ⟨fun t ↦ (1-t)•x+t•y,by fun_prop,by simp,?_,?_⟩
      · intro t ht i hi
        change (1-t)*x i+t*y i=p i
        rw [show x i=p i from held_eq p e n v hi,show y i=p i from held_eq p e n u hi]
        ring
      · exact fun t ht z ↦ shapePath_concave hx hy (hheld 0 hm.1) (hheld 3 hm.2) ht z
  obtain ⟨g,hgc,hg0,hgh,hgi⟩ := hpath
  let f := lift p e n ∘ g
  have hf : Tendsto f (𝓝[>] 0) (𝓝 v) := by
    have H := ((lift_continuous p e n).continuousAt.comp hgc)
    change Tendsto f (𝓝 0) (𝓝 (f 0)) at H
    rw [show f 0=v by unfold f; rw [Function.comp_apply,hg0,lift_scaled p e hn]] at H
    exact H.mono_left nhdsWithin_le_nhds
  have hL : ∀ᶠ t in 𝓝[>] (0:ℝ),J (f t)≤J v := hf.eventually hmax
  have hlow : ∀ᶠ t : ℝ in 𝓝[>] 0,0<t := self_mem_nhdsWithin
  have hhigh : ∀ᶠ t : ℝ in 𝓝[>] 0,t<1 := mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num))
  obtain ⟨t,ht,hlt,hJ⟩ := (hlow.and (hhigh.and hL)).exists
  have ht' : t∈Icc (0:ℝ) 1 := ⟨(show 0<t from ht).le,(show t<1 from hlt).le⟩
  have hF : scaledNuisance p e n (f t)=g t := scaled_lift p e hn _ (hgh t ht')
  rw [he,he,hF] at hJ
  rw [he,he] at hbad
  have HH := Finset.sum_le_sum (s:=Finset.univ.erase j) (fun i _ ↦ hgi t ht' (log (d i-m)))
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum] at HH
  change (1-t)*L x+t*L y≤L (g t) at HH
  change L x- _<L y- _ at hbad
  change L (g t)- _≤L x- _ at hJ
  nlinarith [mul_pos (show 0<t from ht) (show 0<L y-L x by linarith)]

/-- Global conditional maximizer on the concave held slices, with the
same Gaussian nuisance limit as the local selection. -/
theorem physical_fit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1<1)
    (e : Fin k ↪ Fin 4)
    (hmask : (1:Fin 4)∉range e ∧ (2:Fin 4)∉range e ∨
      (0:Fin 4)∉range e ∧ (3:Fin 4)∉range e)
    (s : IIDSample P (distanceLaw p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (ParetoClanMoving.density (Threshold.sampleMin s n w) (scaledNuisance p e n v 3)
              (scaledNuisance p e n v 0) (scaledNuisance p e n v 1)
              (scaledNuisance p e n v 2) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨m,hm,hlim,hmax⟩ := ParetoClanConditionalFit.physical_fit hp ha e s
  refine ⟨m,hm,hlim,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  obtain ⟨hD,j,hj,hstrict,hM⟩ := hgood
  exact hw ⟨hD,j,hj,hstrict,local_max_global e hn hmask (fun i ↦ s.obs i w) j
    (Threshold.sampleMin s n w) hstrict (m n w) hD hM⟩

end Asymptotics.ParetoClanConditionalGlobal
