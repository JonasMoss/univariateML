module

public import Asymptotics.Families.BBinomGrowingLocal
public import Asymptotics.Families.BetaBinomialGrowingRecovery
import all Asymptotics.Families.BBinomGrowingLocal
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real InnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix ContDiff

namespace Asymptotics.BBinomFreeGrowingFace
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "W" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Coordinates alpha, beta/N and 1/N. No shape is held. -/
def rest (p : V) : W := !₂[p 1,p 2]
def truth (a q : ℝ) : V := !₂[a,q,0]
def domain : Set V := {p | 0<p 0 ∧ rest p∈BBinomGrowingFace.domain}
def mass (k : ℕ) (p : V) := BBinomGrowingFace.mass (p 0) k (rest p)
def denom (p : V) := p 1+(p 0-1)*p 2
def reflected (p : V) := !₂[p 0,(denom p)⁻¹,-p 2/denom p]

theorem reflected_eq (p : V) : reflected p=BBinomGrowingFace.reflected (p 0) (rest p) := by
  ext i
  fin_cases i <;> rfl

theorem reflected_truth (a q : ℝ) :
    reflected (truth a q)=BNBinomNegativeBinomialFace.truth a q⁻¹ := by
  rw [reflected_eq]
  exact BBinomGrowingFace.reflected_truth a q

theorem reflected_smooth {p : V} (hp : denom p≠0) : ContDiffAt ℝ 2 reflected p := by
  have hc (i : Fin 3) : ContDiffAt ℝ 2 (fun p : V ↦ p i) p := contDiffAt_piLp_apply 2
  have hd : ContDiffAt ℝ 2 denom p := by unfold denom; fun_prop
  apply contDiffAt_piLp' 2
  intro i
  fin_cases i
  · exact hc 0
  · exact hd.inv hp
  · exact (hc 2).neg.div hd hp

def smoothLog (q : ℝ) (k : ℕ) (p : V) :=
  BBinomGrowingFace.smoothLog (p 0) q k (rest p)

theorem smooth_log_ge {q : ℝ} (hq : 0<q) {p : V} (hp : p∈domain)
    (hnear : p 2<p 1) (h0 : q/2≤p 1) (k : ℕ) (hk : p 2*(k:ℝ)≤1) :
    log (mass k p)≤smoothLog q k p :=
  BBinomGrowingFace.smooth_log_ge hp.1 hq hp.2 hnear h0 k hk

theorem smooth_log_eq {q : ℝ} (hq : 0<q) {p : V} (hp : p∈domain)
    (hnear : p 2<p 1) (h0 : q/2≤p 1) (k : ℕ) (hk : p 2*(k:ℝ)≤1/2) :
    log (mass k p)=smoothLog q k p :=
  BBinomGrowingFace.smooth_log_eq hp.1 hq hp.2 hnear h0 k hk

theorem smoothLog_eventually_eq {a q : ℝ} (hq : 0<q) (k : ℕ) :
    smoothLog q k =ᶠ[𝓝 (truth a q)] fun p ↦ BNBinomNegativeBinomialFace.extLog k (reflected p) := by
  have hd : ∀ᶠ p : V in 𝓝 (truth a q),0<denom p :=
    (show Continuous denom by unfold denom; fun_prop).continuousAt.eventually
      (Ioi_mem_nhds (by simpa [denom,truth] using hq))
  have hN (j : ℕ) : ∀ᶠ p : V in 𝓝 (truth a q),
      BBinomGrowingFace.threshold q≤BBinomGrowingFace.numArg j (rest p) := by
    have hc : Continuous (fun p : V ↦ 1-p 2*(j:ℝ)) := by fun_prop
    have h : BBinomGrowingFace.threshold q<BBinomGrowingFace.numArg j (rest (truth a q)) := by
      change min (1/2) (q/2)<1-0*(j:ℝ)
      linarith [min_le_left (1/2:ℝ) (q/2)]
    exact (hc.continuousAt.eventually (Ioi_mem_nhds h)).mono fun _ h ↦ h.le
  have hD (j : ℕ) : ∀ᶠ p : V in 𝓝 (truth a q),
      BBinomGrowingFace.threshold q≤BBinomGrowingFace.denArg j (rest p) := by
    have hc : Continuous (fun p : V ↦ 1+p 1-p 2*((j:ℝ)+1)) := by fun_prop
    have h : BBinomGrowingFace.threshold q<BBinomGrowingFace.denArg j (rest (truth a q)) := by
      change min (1/2) (q/2)<1+q-0*((j:ℝ)+1)
      linarith [min_le_left (1/2:ℝ) (q/2)]
    exact (hc.continuousAt.eventually (Ioi_mem_nhds h)).mono fun _ h ↦ h.le
  have hfinite : ∀ᶠ p : V in 𝓝 (truth a q), ∀ j∈Finset.range k,
      BBinomGrowingFace.threshold q≤BBinomGrowingFace.numArg j (rest p) ∧
      BBinomGrowingFace.threshold q≤BBinomGrowingFace.denArg j (rest p) := by
    apply (Filter.eventually_all_finset _).mpr
    intro j hj
    exact (hN j).and (hD j)
  filter_upwards [hd,hfinite] with p hp hs
  unfold smoothLog BBinomGrowingFace.smoothLog BNBinomNegativeBinomialFace.extLog BBinomGrowingFace.zeroLog
  rw [reflected_eq]
  congr 1
  apply Finset.sum_congr rfl
  intro j hj
  exact BBinomGrowingFace.smoothStep_eq (a:=p 0) (p:=rest p) hq hp j (hs j hj).1 (hs j hj).2

theorem reflected_derivative_injective {a q : ℝ} (hq : 0<q) :
    Function.Injective (fderiv ℝ reflected (truth a q)) := by
  let g : V→V := fun w ↦ !₂[w 0,(1+(w 0-1)*w 2)/w 1,-w 2/w 1]
  have hd : denom (truth a q)≠0 := by simpa [denom,truth] using hq.ne'
  have hg : DifferentiableAt ℝ g (reflected (truth a q)) := by
    have h : (reflected (truth a q)) 1≠0 := by rw [reflected_truth]; exact inv_ne_zero hq.ne'
    have hc (i : Fin 3) : ContDiffAt ℝ 2 (fun p : V ↦ p i) (reflected (truth a q)) := contDiffAt_piLp_apply 2
    have hg : ContDiffAt ℝ 2 g (reflected (truth a q)) := by
      apply contDiffAt_piLp' 2
      intro i
      fin_cases i
      · exact hc 0
      · exact (contDiffAt_const.add ((hc 0).sub contDiffAt_const |>.mul (hc 2))).div (hc 1) h
      · exact (hc 2).neg.div (hc 1) h
    exact hg.differentiableAt (by norm_num)
  have hf := (reflected_smooth hd).differentiableAt (by norm_num)
  have hcomp := hg.hasFDerivAt.comp (truth a q) hf.hasFDerivAt
  have he : (fun p : V ↦ p)=ᶠ[𝓝 (truth a q)] fun p ↦ g (reflected p) := by
    have hh : ∀ᶠ p : V in 𝓝 (truth a q), denom p≠0 :=
      (show Continuous denom by unfold denom; fun_prop).continuousAt.eventually
        (isOpen_ne.mem_nhds hd)
    filter_upwards [hh] with p hp
    ext i
    fin_cases i
    · rfl
    · change p 1=(1+(p 0-1)*(-p 2/denom p))/(denom p)⁻¹
      field_simp [hp]
      unfold denom
      ring
    · change p 2=-(-p 2/denom p)/(denom p)⁻¹
      field_simp [hp]
  have hi := (hcomp.congr_of_eventuallyEq he).unique (hasFDerivAt_id (truth a q))
  intro x y hxy
  have hx := congrArg (fun l : V→L[ℝ]V ↦ l x) hi
  have hy := congrArg (fun l : V→L[ℝ]V ↦ l y) hi
  change fderiv ℝ g (reflected (truth a q)) (fderiv ℝ reflected (truth a q) x)=x at hx
  change fderiv ℝ g (reflected (truth a q)) (fderiv ℝ reflected (truth a q) y)=y at hy
  rw [hxy,hy] at hx
  exact hx.symm

def pullMap (a q : ℝ) := fderiv ℝ reflected (truth a q)
def score (a q : ℝ) (k : ℕ) := (pullMap a q).adjoint
  (BNBinomNegativeBinomialFace.score k (BNBinomNegativeBinomialFace.truth a q⁻¹))
def information (a q : ℝ) := Held.information (pullMap a q)
  (BNBinomNegativeBinomialFace.information (BNBinomNegativeBinomialFace.truth a q⁻¹))

theorem scoreMoments {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ScoreMoments (BBinomGrowingFace.law a q) (score a q) (information a q) :=
  Held.scoreMoments_restrict (BNBinomNegativeBinomialFace.scoreMoments ha (inv_pos.mpr hq))
    (pullMap a q) (reflected_derivative_injective hq)

open DiscreteGrowingSizeFace

theorem truth_mem {a q : ℝ} (ha : 0<a) (hq : 0<q) : truth a q∈domain :=
  ⟨ha,BBinomGrowingFace.truth_mem hq⟩

theorem normalized {p : V} (hp : p∈domain) : HasSum (fun k ↦ mass k p) 1 :=
  BBinomGrowingFace.normalized hp.1 hp.2

theorem mass_nonneg {p : V} (hp : p∈domain) (k : ℕ) : 0≤mass k p :=
  BBinomGrowingFace.mass_nonneg hp.1 hp.2 k

theorem truth_mass (a q : ℝ) (k : ℕ) : mass k (truth a q)=BBinomGrowingFace.mass a k (BBinomGrowingFace.truth q) := rfl

theorem truth_positive {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    0<mass k (truth a q) := BBinomGrowingFace.truth_positive ha hq k

def ratios (w : ℝ×ℝ×ℝ×ℝ) : ℝ×ℝ×ℝ :=
  (w.2.1/w.1,2*w.2.2.1/w.2.1,3*w.2.2.2/w.2.2.1)

def cells (p : V) : ℝ×ℝ×ℝ×ℝ :=
  (mass 0 p,mass 1 p,mass 2 p,mass 3 p)

def baseDen (p : V) := 1+p 1-p 2
def first (p : V) := p 0/baseDen p
def linear (p : V) := (1-p 0*p 2)/baseDen p
def quadratic (p : V) := p 2/baseDen p

def extractS (w : ℝ×ℝ×ℝ) : ℝ :=
  (w.2.2-2*w.2.1+w.1)/(2*(w.2.2-w.2.1-1))
def extractD (w : ℝ×ℝ×ℝ) : ℝ :=
  w.2.1-w.1-extractS w*(w.2.1-1)

def recover (w : ℝ×ℝ×ℝ) : V :=
  let r := w.1
  let d := extractD w
  let s := extractS w
  let z := sqrt (d^2+4*r*s)
  let t := 2*s/(d+z)
  let D := 2/(d+z)
  !₂[r*D,D-1+t,t]

theorem baseDen_pos {p : V} (hp : p∈domain) : 0<baseDen p := by
  have ht : p 2≤1 := by
    rcases hp.2.2 with ht | ⟨N,hN,ht⟩
    · rw [show p 2=0 from ht]; norm_num
    · rw [show p 2=(N:ℝ)⁻¹ from ht]
      exact (inv_le_one₀ (by exact_mod_cast hN)).mpr (by exact_mod_cast hN)
  have hq : 0<p 1 := hp.2.1
  unfold baseDen
  linarith

theorem ratio_eq {p : V} (hp : p∈domain) (j : ℕ)
    (hj : 0<mass (j+1) p) :
    ((j:ℝ)+1)*mass (j+1) p/mass j p=
      (p 0+(j:ℝ))*(1-p 2*(j:ℝ))/(1+p 1-p 2*((j:ℝ)+1)) := by
  change ((j:ℝ)+1)*BBinomGrowingFace.mass (p 0) (j+1) (rest p)/
     BBinomGrowingFace.mass (p 0) j (rest p)=_
  rcases hp.2.2 with ht | ⟨N,hN,ht⟩
  · have h := BBinomGrowingFace.face_step hp.1 hp.2 ht j
    change p 2=0 at ht
    simpa [rest,ht] using h
  · have hjN : j<N := by
      by_contra! h
      have hz := BBinomGrowingFace.finite_mass hN ht (p 0) (j+1)
      have hzero := BBinomGrowingFace.cell_zero_beyond (show N<j+1 by omega)
        (p 0) ((rest p) 0*(N:ℝ))
      unfold mass at hj
      rw [hz,hzero] at hj
      exact lt_irrefl _ hj
    exact BBinomGrowingFace.finite_step hp.1 hp.2 hN ht hjN

theorem ratio_compact {p : V} (hp : p∈domain) (j : ℕ)
    (hj : 0<mass (j+1) p) :
    ((j:ℝ)+1)*mass (j+1) p/mass j p=
      (first p+linear p*j-quadratic p*j^2)/(1-quadratic p*j) := by
  rw [ratio_eq hp j hj]
  have hD := baseDen_pos hp
  unfold first linear quadratic
  have he : 1+p 1-p 2*((j:ℝ)+1)=baseDen p-p 2*j := by unfold baseDen; ring
  rw [he,show 1-p 2/baseDen p*j=(baseDen p-p 2*j)/baseDen p by field_simp]
  rw [show p 0/baseDen p+(1-p 0*p 2)/baseDen p*j-p 2/baseDen p*j^2=
      (p 0+(j:ℝ))*(1-p 2*j)/baseDen p by field_simp; ring]
  rw [div_div_div_cancel_right₀ hD.ne']

theorem ratios_recover {p : V} (hp : p∈domain)
    (h1 : 0<mass 1 p) (h2 : 0<mass 2 p) (h3 : 0<mass 3 p)
    (he : (ratios (cells p)).2.2-(ratios (cells p)).2.1-1≠0) :
    recover (ratios (cells p))=p := by
  let w := ratios (cells p)
  have hr : w.1=first p := by
    have h := ratio_compact hp 0 h1
    simpa [w,ratios,cells] using h
  have hR : w.2.1*(1-quadratic p)=first p+linear p-quadratic p := by
    have h : w.2.1=(first p+linear p-quadratic p)/(1-quadratic p) := by
      have hh := ratio_compact hp 1 h2
      norm_num [w,ratios,cells] at hh ⊢
      exact hh
    have ht : 1-quadratic p≠0 := by
      intro hz
      rw [hz,div_zero] at h
      have hw : 0<w.2.1 := by change 0<2*mass 2 p/mass 1 p; positivity
      exact hw.ne' h
    exact (eq_div_iff ht).mp h
  have hT : w.2.2*(1-2*quadratic p)=first p+2*linear p-4*quadratic p := by
    have h : w.2.2=(first p+2*linear p-4*quadratic p)/(1-2*quadratic p) := by
      have hh := ratio_compact hp 2 h3
      norm_num [w,ratios,cells,mul_comm (quadratic p) 2,mul_comm (linear p) 2,
        mul_comm (quadratic p) 4] at hh ⊢
      exact hh
    have ht : 1-2*quadratic p≠0 := by
      intro hz
      rw [hz,div_zero] at h
      have hw : 0<w.2.2 := by change 0<3*mass 3 p/mass 2 p; positivity
      exact hw.ne' h
    exact (eq_div_iff ht).mp h
  have hs : extractS w=quadratic p := by
    unfold extractS
    apply (div_eq_iff (mul_ne_zero (by norm_num) he)).mpr
    nlinarith only [hr,hR,hT]
  have hd : extractD w=linear p := by unfold extractD; rw [hs]; nlinarith only [hr,hR]
  have hD := baseDen_pos hp
  have ht : 0≤p 2 := lattice_nonneg hp.2.2
  have hroot : sqrt ((linear p)^2+4*first p*quadratic p)=(1+p 0*p 2)/baseDen p := by
    rw [show (linear p)^2+4*first p*quadratic p=((1+p 0*p 2)/baseDen p)^2 by
      unfold linear first quadratic; field_simp; ring, sqrt_sq]
    exact div_nonneg (by nlinarith only [mul_nonneg hp.1.le ht]) hD.le
  have hplus : linear p+(1+p 0*p 2)/baseDen p=2/baseDen p := by unfold linear; ring
  change recover w=p
  unfold recover
  dsimp only
  rw [hd,hs,hr,hroot,hplus]
  ext i
  fin_cases i
  · change first p*(2/(2/baseDen p))=p 0
    unfold first; field_simp
  · change 2/(2/baseDen p)-1+2*quadratic p/(2/baseDen p)=p 1
    unfold quadratic; field_simp; unfold baseDen; ring
  · change 2*quadratic p/(2/baseDen p)=p 2
    unfold quadratic; field_simp


theorem ratios_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ratios (cells (truth a q))=(a/(1+q),(a+1)/(1+q),(a+2)/(1+q)) := by
  have hp := truth_mem ha hq
  have h0 := ratio_eq hp 0 (truth_positive ha hq 1)
  have h1 := ratio_eq hp 1 (truth_positive ha hq 2)
  have h2 := ratio_eq hp 2 (truth_positive ha hq 3)
  unfold ratios cells
  refine Prod.ext ?_ (Prod.ext ?_ ?_)
  · simpa [truth] using h0
  · norm_num [truth] at h1 ⊢
    exact h1
  · norm_num [truth] at h2 ⊢
    exact h2

theorem ratios_truth_den_ne {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    (ratios (cells (truth a q))).2.2-(ratios (cells (truth a q))).2.1-1≠0 := by
  rw [ratios_truth ha hq]
  change (a+2)/(1+q)-(a+1)/(1+q)-1≠0
  intro h
  have hq' : 1+q≠0 := by linarith
  field_simp [hq'] at h
  linarith

theorem recover_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    recover (ratios (cells (truth a q)))=truth a q :=
  ratios_recover (truth_mem ha hq) (truth_positive ha hq 1)
    (truth_positive ha hq 2) (truth_positive ha hq 3) (ratios_truth_den_ne ha hq)

theorem recover_continuous_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ContinuousAt (recover ∘ ratios) (cells (truth a q)) := by
  have h0 := (truth_positive ha hq 0).ne'
  have h1 := (truth_positive ha hq 1).ne'
  have h2 := (truth_positive ha hq 2).ne'
  have hRat : ContinuousAt ratios (cells (truth a q)) := by
    unfold ratios
    fun_prop (disch := first | exact h0 | exact h1 | exact h2)
  refine ContinuousAt.comp (x:=cells (truth a q)) (f:=ratios) ?_ hRat
  let w := ratios (cells (truth a q))
  have hden : 2*(w.2.2-w.2.1-1)≠0 :=
    mul_ne_zero (by norm_num) (ratios_truth_den_ne ha hq)
  have hs : extractS w=0 := by
    unfold w extractS
    rw [ratios_truth ha hq]
    change ((a+2)/(1+q)-2*((a+1)/(1+q))+a/(1+q))/(2*((a+2)/(1+q)-(a+1)/(1+q)-1))=0
    rw [show (a+2)/(1+q)-2*((a+1)/(1+q))+a/(1+q)=0 by
      field_simp [show 1+q≠0 by linarith]; ring,zero_div]
  have hd : extractD w=(1+q)⁻¹ := by
    unfold extractD
    rw [hs]
    unfold w
    rw [ratios_truth ha hq]
    change (a+1)/(1+q)-a/(1+q)-0*((a+1)/(1+q)-1)=(1+q)⁻¹
    field_simp [show 1+q≠0 by linarith]
    ring
  have hdpos : 0<extractD w := by rw [hd]; positivity
  have hroot : 0<(extractD w)^2+4*w.1*extractS w := by rw [hs,mul_zero,add_zero]; exact pow_pos hdpos _
  have hplus : extractD w+sqrt ((extractD w)^2+4*w.1*extractS w)≠0 :=
    (add_pos_of_pos_of_nonneg hdpos (sqrt_nonneg _)).ne'
  change ContinuousAt recover w
  unfold recover
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> unfold extractD extractS at * <;> fun_prop
    (disch := first | exact hden | exact hplus | exact hroot.ne')

theorem mass_separation {a q : ℝ} (ha : 0<a) (hq : 0<q) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0,∀ p∈domain, ε≤dist p (truth a q) →
      ∃ j∈Finset.range 4,δ≤|mass j p-mass j (truth a q)| := by
  have h0 := (truth_positive ha hq 0).ne'
  have h1 := (truth_positive ha hq 1).ne'
  have h2 := (truth_positive ha hq 2).ne'
  let D : ℝ×ℝ×ℝ×ℝ → ℝ := fun z ↦ (ratios z).2.2-(ratios z).2.1-1
  have hDc : ContinuousAt D (cells (truth a q)) := by
    unfold D ratios
    fun_prop (disch := first | exact h0 | exact h1 | exact h2)
  have hD : D (cells (truth a q))≠0 := ratios_truth_den_ne ha hq
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (recover_continuous_truth ha hq) ε hε
  obtain ⟨e,he,hden⟩ := Metric.continuousAt_iff.mp hDc (abs (D (cells (truth a q)))) (abs_pos.mpr hD)
  let δ := min d (min e (min (mass 1 (truth a q)/2)
    (min (mass 2 (truth a q)/2) (mass 3 (truth a q)/2))))
  have hδ : 0<δ := by
    unfold δ
    exact lt_min hd (lt_min he (lt_min (half_pos (truth_positive ha hq 1))
      (lt_min (half_pos (truth_positive ha hq 2)) (half_pos (truth_positive ha hq 3)))))
  refine ⟨δ,hδ,?_⟩
  intro p hp hpdist
  by_contra! hn
  have hclose : dist (cells p) (cells (truth a q))<δ := by
    simp only [cells,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by decide),hn 1 (by decide),hn 2 (by decide),hn 3 (by decide)⟩
  have hde : D (cells p)≠0 := by
    intro hz
    have hh := hden (hclose.trans_le (by unfold δ; exact (min_le_right _ _).trans (min_le_left _ _)))
    rw [hz,Real.dist_eq,zero_sub,abs_neg] at hh
    exact lt_irrefl _ hh
  have hp1 : 0<mass 1 p := by
    have hh := (abs_lt.mp (hn 1 (by decide))).1
    have he' : δ≤mass 1 (truth a q)/2 := by unfold δ; grind only [min_le_left,min_le_right]
    linarith [truth_positive ha hq 1]
  have hp2 : 0<mass 2 p := by
    have hh := (abs_lt.mp (hn 2 (by decide))).1
    have he' : δ≤mass 2 (truth a q)/2 := by unfold δ; grind only [min_le_left,min_le_right]
    linarith [truth_positive ha hq 2]
  have hp3 : 0<mass 3 p := by
    have hh := (abs_lt.mp (hn 3 (by decide))).1
    have he' : δ≤mass 3 (truth a q)/2 := by unfold δ; grind only [min_le_left,min_le_right]
    linarith [truth_positive ha hq 3]
  have hh := hnear (hclose.trans_le (min_le_left _ _))
  change dist (recover (ratios (cells p))) (recover (ratios (cells (truth a q))))<ε at hh
  rw [ratios_recover hp hp1 hp2 hp3 hde,recover_truth ha hq] at hh
  exact hpdist.not_gt hh

theorem consistent_restricted {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a q : ℝ} (ha : 0<a) (hq : 0<q)
    (s : IIDSample P (BBinomGrowingFace.law a q))
    {D : Set V} (hD : D⊆domain) (hp : truth a q∈D)
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass D m) :
    Consistent P m.estimate (truth a q) :=
  product_consistent_of_mass_recovery hp (truth_positive ha hq)
    (BBinomGrowingFace.truth_singleton ha hq) (BBinomGrowingFace.truth_integrable ha hq)
    (fun p hp ↦ ⟨mass_nonneg (hD hp),normalized (hD hp)⟩)
    (Finset.range 4) (fun _ hε ↦ by
      obtain ⟨δ,hδ,h⟩ := mass_separation ha hq hε
      exact ⟨δ,hδ,fun p hp ↦ h p (hD hp)⟩) s m hm

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a q : ℝ} (ha : 0<a) (hq : 0<q)
    (s : IIDSample P (BBinomGrowingFace.law a q))
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass domain m) :
    Consistent P m.estimate (truth a q) :=
  consistent_restricted ha hq s Subset.rfl (truth_mem ha hq) m hm

def zeroLog (p : V) := BNBinomNegativeBinomialFace.seamZero (reflected p)
def numArg (j : ℕ) (p : V) := 1-p 2*(j:ℝ)
def denArg (j : ℕ) (p : V) := 1+p 1-p 2*((j:ℝ)+1)
def alphaArg (j : ℕ) (p : V) := p 0+j

def ambientStep (a q : ℝ) (j : ℕ) (p : V) :=
  ClippedLog.f (a/2) (alphaArg j p)+ClippedLog.f (BBinomGrowingFace.threshold q) (numArg j p)-
    ClippedLog.f (BBinomGrowingFace.threshold q) (denArg j p)-log ((j:ℝ)+1)
def ambientLog (a q : ℝ) (k : ℕ) (p : V) := zeroLog p+∑ j∈Finset.range k,ambientStep a q j p

theorem ambient_eq {a q : ℝ} {p : V} (ha : a/2≤p 0) (k : ℕ) :
    ambientLog a q k p=smoothLog q k p := by
  unfold ambientLog smoothLog BBinomGrowingFace.smoothLog zeroLog BBinomGrowingFace.zeroLog
  rw [reflected_eq]
  congr 1
  apply Finset.sum_congr rfl
  intro j hj
  unfold ambientStep BBinomGrowingFace.smoothStep
  rw [ClippedLog.high_f (show a/2≤alphaArg j p by unfold alphaArg; linarith [Nat.cast_nonneg (α:=ℝ) j])]
  rfl

theorem ambientLog_eventually_eq {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    ambientLog a q k =ᶠ[𝓝 (truth a q)] fun p ↦ BNBinomNegativeBinomialFace.extLog k (reflected p) := by
  have h : ∀ᶠ p : V in 𝓝 (truth a q), a/2≤p 0 := by
    have he : a/2<(truth a q) 0 := by change a/2<a; linarith
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousAt.eventually (Ioi_mem_nhds he)).mono fun _ h ↦ h.le
  apply EventuallyEq.trans _ (smoothLog_eventually_eq hq k)
  exact h.mono fun p hp ↦ ambient_eq hp k

theorem zero_smooth_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ContDiffAt ℝ 2 zeroLog (truth a q) := by
  have h := BNBinomNegativeBinomialFace.seamZero_contDiffAt
    (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq))
  rw [← reflected_truth] at h
  exact h.comp _ (reflected_smooth (by simpa [denom,truth] using hq.ne'))

theorem ambientStep_contDiff {a q : ℝ} (ha : 0<a) (hq : 0<q) (j : ℕ) :
    ContDiff ℝ 2 (ambientStep a q j) := by
  unfold ambientStep
  have hc (i : Fin 3) : ContDiff ℝ 2 (fun p : V ↦ p i) := (pr i).contDiff
  have hA : ContDiff ℝ 2 (alphaArg j) := by unfold alphaArg; fun_prop
  have hn : ContDiff ℝ 2 (numArg j) := by unfold numArg; fun_prop
  have hd : ContDiff ℝ 2 (denArg j) := by unfold denArg; fun_prop
  exact ((((ClippedLog.contDiff_f (half_pos ha)).comp hA).add
    ((ClippedLog.contDiff_f (BBinomGrowingFace.threshold_pos hq)).comp hn)).sub
    ((ClippedLog.contDiff_f (BBinomGrowingFace.threshold_pos hq)).comp hd)).sub contDiff_const

theorem ambientLog_contDiffAt {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) : ContDiffAt ℝ 2 (ambientLog a q k) p := by
  induction k with
  | zero =>
    have he : ambientLog a q 0=zeroLog := by funext p; simp [ambientLog]
    rw [he]; exact hp
  | succ k ih =>
    have he : ambientLog a q (k+1)=fun p ↦ ambientLog a q k p+ambientStep a q k p := by
      funext p; simp [ambientLog,Finset.sum_range_succ,add_assoc]
    rw [he]
    exact ih.add (ambientStep_contDiff ha hq k).contDiffAt

def gradientLog (a q : ℝ) (k : ℕ) (p : V) := gradient (ambientLog a q k) p
def hessian (a q : ℝ) (k : ℕ) (p : V) := fderiv ℝ (gradientLog a q k) p

theorem gradient_deriv {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) :
    HasFDerivAt (ambientLog a q k) (innerSL ℝ (gradientLog a q k p)) p := by
  have h := (ambientLog_contDiffAt ha hq hp k).differentiableAt (by norm_num) |>.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ V ((toDual ℝ V).symm (fderiv ℝ (ambientLog a q k) p)) v=_
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem gradient_contDiffAt {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) : ContDiffAt ℝ 1 (gradientLog a q k) p := by
  unfold gradientLog gradient
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
    ((ambientLog_contDiffAt ha hq hp k).fderiv_right (m:=1) (by norm_num))

theorem hessian_continuousAt {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) : ContinuousAt (hessian a q k) p :=
  (gradient_contDiffAt ha hq hp k).continuousAt_fderiv (by norm_num)

def adjL : (V→L[ℝ]V)→L[ℝ](V→L[ℝ]V) :=
  (ContinuousLinearMap.adjoint : (V→L[ℝ]V)≃ₗᵢ[ℝ](V→L[ℝ]V)).toContinuousLinearMap

def pullScore (k : ℕ) (p : V) :=
  (fderiv ℝ reflected p).adjoint (BNBinomNegativeBinomialFace.score k (reflected p))

theorem gradient_pull_eventually {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    gradientLog a q k =ᶠ[𝓝 (truth a q)] pullScore k := by
  have hF := reflected_smooth (p:=truth a q) (by simpa [denom,truth] using hq.ne')
  have hB := BNBinomNegativeBinomialFace.extLog_contDiffAt
    (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq)) k
  rw [← reflected_truth] at hB
  have hB' := hF.continuousAt.tendsto.eventually (hB.eventually (by norm_num))
  filter_upwards [(ambientLog_eventually_eq ha hq k).gradient,
    hF.eventually (by norm_num),hB'] with p hp hf hb
  change gradient (ambientLog a q k) p=pullScore k p
  rw [hp]
  have h := (hb.differentiableAt (by norm_num)).hasFDerivAt.comp p
    (hf.differentiableAt (by norm_num)).hasFDerivAt
  apply ext_inner_right ℝ
  intro v
  unfold gradient pullScore BNBinomNegativeBinomialFace.score
  rw [show (fun p ↦ BNBinomNegativeBinomialFace.extLog k (reflected p))=
    BNBinomNegativeBinomialFace.extLog k ∘ reflected from rfl,h.fderiv]
  change ⟪(toDual ℝ V).symm ((fderiv ℝ (BNBinomNegativeBinomialFace.extLog k) (reflected p)).comp
      (fderiv ℝ reflected p)),v⟫_ℝ=
    ⟪(fderiv ℝ reflected p).adjoint ((toDual ℝ V).symm
      (fderiv ℝ (BNBinomNegativeBinomialFace.extLog k) (reflected p))),v⟫_ℝ
  rw [ContinuousLinearMap.adjoint_inner_left]
  change toDual ℝ V ((toDual ℝ V).symm _) v=toDual ℝ V ((toDual ℝ V).symm _) _
  rw [LinearIsometryEquiv.apply_symm_apply,LinearIsometryEquiv.apply_symm_apply]
  rfl

theorem gradient_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    gradientLog a q k (truth a q)=score a q k := by
  rw [(gradient_pull_eventually ha hq k).eq_of_nhds]
  simp [pullScore,score,pullMap,reflected_truth]

def pullAdj (p : V) := adjL (fderiv ℝ reflected p)
def pullHess (k : ℕ) (p : V) : V→L[ℝ]V :=
  Held.compress (fderiv ℝ reflected p) (BNBinomNegativeBinomialFace.hessian k (reflected p))+
    (fderiv ℝ pullAdj p).flip (BNBinomNegativeBinomialFace.score k (reflected p))

theorem hessian_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    hessian a q k (truth a q)=pullHess k (truth a q) := by
  have hc := reflected_smooth (p:=truth a q) (by simpa [denom,truth] using hq.ne')
  have hA : ContDiffAt ℝ 1 pullAdj (truth a q) :=
    adjL.contDiff.contDiffAt.comp _ (hc.fderiv_right (m:=1) (by norm_num))
  have hB := BNBinomNegativeBinomialFace.score_contDiffAt
    (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq)) k
  rw [← reflected_truth] at hB
  have hd := (hA.differentiableAt (by norm_num)).hasFDerivAt.clm_apply
    ((hB.differentiableAt (by norm_num)).hasFDerivAt.comp (truth a q)
      (hc.differentiableAt (by norm_num)).hasFDerivAt)
  unfold hessian
  rw [(gradient_pull_eventually ha hq k).fderiv_eq]
  exact hd.fderiv

theorem mean_hessian {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    (∫ k,hessian a q k (truth a q) ∂BBinomGrowingFace.law a q)=-op (information a q) := by
  have hG := (BNBinomNegativeBinomialFace.score_memLp ha (inv_pos.mpr hq)).integrable (by norm_num)
  have hH := BNBinomNegativeBinomialFace.hessian_integrable ha (inv_pos.mpr hq)
  let A := pullMap a q
  let D := (fderiv ℝ pullAdj (truth a q)).flip
  simp_rw [hessian_truth ha hq,pullHess,reflected_truth]
  change (∫ k,Held.compress A (BNBinomNegativeBinomialFace.hessian k (BNBinomNegativeBinomialFace.truth a q⁻¹))+
    D (BNBinomNegativeBinomialFace.score k (BNBinomNegativeBinomialFace.truth a q⁻¹))
      ∂BBinomGrowingFace.law a q)=_
  unfold BBinomGrowingFace.law
  rw [integral_add ((Held.compress A).integrable_comp hH) (D.integrable_comp hG),
    (Held.compress A).integral_comp_comm hH,D.integral_comp_comm hG,
    BNBinomNegativeBinomialFace.mean_hessian ha (inv_pos.mpr hq),
    BNBinomNegativeBinomialFace.score_centered ha (inv_pos.mpr hq),map_zero,add_zero,map_neg]
  congr 1
  rw [information,Held.information_operator,Held.compress_apply]

def numLin (j : ℕ) : V→L[ℝ]ℝ := -(j:ℝ) • pr 2
def denLin (j : ℕ) : V→L[ℝ]ℝ := pr 1-((j:ℝ)+1) • pr 2

theorem num_deriv (j : ℕ) (p : V) : HasFDerivAt (numArg j) (numLin j) p := by
  have h := ((pr 2).hasFDerivAt (x:=p)).mul_const (j:ℝ) |>.const_sub 1
  unfold numArg numLin
  have he : (-(j:ℝ) • pr 2 : V→L[ℝ]ℝ)= -((j:ℝ) • pr 2) := by
    ext v; simp
  rw [he]
  exact h

theorem den_deriv (j : ℕ) (p : V) : HasFDerivAt (denArg j) (denLin j) p := by
  have h := ((pr 1).hasFDerivAt (x:=p)).const_add 1 |>.sub
    (((pr 2).hasFDerivAt (x:=p)).mul_const ((j:ℝ)+1))
  exact h

theorem alpha_deriv (j : ℕ) (p : V) : HasFDerivAt (alphaArg j) (pr 0) p :=
  ((pr 0).hasFDerivAt (x:=p)).add_const (j:ℝ)

def affGrad (l : V→L[ℝ]ℝ) : V := l.adjoint 1

theorem affGrad_inner (l : V→L[ℝ]ℝ) (v : V) :
    ⟪affGrad l,v⟫_ℝ=l v := by
  rw [affGrad,l.adjoint_inner_left]
  simp

def stepGrad (a q : ℝ) (j : ℕ) (p : V) : V :=
  ClippedLog.g (a/2) (alphaArg j p) • affGrad (pr 0)+
  ClippedLog.g (BBinomGrowingFace.threshold q) (numArg j p) • affGrad (numLin j)-
  ClippedLog.g (BBinomGrowingFace.threshold q) (denArg j p) • affGrad (denLin j)

def stepHess (a q : ℝ) (j : ℕ) (p : V) : V→L[ℝ]V :=
  ClippedLog.H (a/2) (alphaArg j p) • (pr 0).smulRight (affGrad (pr 0))+
  ClippedLog.H (BBinomGrowingFace.threshold q) (numArg j p) • (numLin j).smulRight (affGrad (numLin j))-
  ClippedLog.H (BBinomGrowingFace.threshold q) (denArg j p) • (denLin j).smulRight (affGrad (denLin j))

theorem step_deriv {a q : ℝ} (ha : 0<a) (hq : 0<q) (j : ℕ) (p : V) :
    HasFDerivAt (ambientStep a q j) (innerSL ℝ (stepGrad a q j p)) p := by
  have hA := (ClippedLog.hasDerivAt_f (half_pos ha) (alphaArg j p)).comp_hasFDerivAt p (alpha_deriv j p)
  have hn := (ClippedLog.hasDerivAt_f (BBinomGrowingFace.threshold_pos hq) (numArg j p)).comp_hasFDerivAt p (num_deriv j p)
  have hd := (ClippedLog.hasDerivAt_f (BBinomGrowingFace.threshold_pos hq) (denArg j p)).comp_hasFDerivAt p (den_deriv j p)
  have h := ((hA.add hn).sub hd).sub_const (log ((j:ℝ)+1))
  apply h.congr_fderiv
  ext v
  simp [stepGrad,affGrad_inner]

theorem stepGrad_deriv {a q : ℝ} (ha : 0<a) (hq : 0<q) (j : ℕ) (p : V) :
    HasFDerivAt (stepGrad a q j) (stepHess a q j p) p := by
  have hA := (ClippedLog.hasDerivAt_g (half_pos ha) (alphaArg j p)).comp_hasFDerivAt p (alpha_deriv j p)
  have hn := (ClippedLog.hasDerivAt_g (BBinomGrowingFace.threshold_pos hq) (numArg j p)).comp_hasFDerivAt p (num_deriv j p)
  have hd := (ClippedLog.hasDerivAt_g (BBinomGrowingFace.threshold_pos hq) (denArg j p)).comp_hasFDerivAt p (den_deriv j p)
  have h := ((hA.smul_const (affGrad (pr 0))).add (hn.smul_const (affGrad (numLin j)))).sub
    (hd.smul_const (affGrad (denLin j)))
  apply h.congr_fderiv
  ext v i
  simp [stepHess,mul_smul]

def zeroHess (p : V) := fderiv ℝ (gradient zeroLog) p

theorem gradient_formula {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) :
    gradientLog a q k p=gradient zeroLog p+∑ j∈Finset.range k,stepGrad a q j p := by
  have hz : HasFDerivAt zeroLog (innerSL ℝ (gradient zeroLog p)) p := by
    have h := (hp.differentiableAt (by norm_num)).hasFDerivAt
    convert h using 1
    ext v
    change toDual ℝ V ((toDual ℝ V).symm (fderiv ℝ zeroLog p)) v=_
    rw [LinearIsometryEquiv.apply_symm_apply]
  have h := hz.add (HasFDerivAt.fun_sum (u:=Finset.range k) fun j _ ↦ step_deriv ha hq j p)
  apply ext_inner_right ℝ
  intro v
  have he := congrArg (fun l : V→L[ℝ]ℝ ↦ l v) ((gradient_deriv ha hq hp k).unique h)
  simpa [inner_add_left,sum_inner] using he

theorem hessian_formula {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) :
    hessian a q k p=zeroHess p+∑ j∈Finset.range k,stepHess a q j p := by
  have hz : ContDiffAt ℝ 1 (gradient zeroLog) p :=
    ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
      (hp.fderiv_right (m:=1) (by norm_num))
  have hd := (hz.differentiableAt (by norm_num)).hasFDerivAt.add
    (HasFDerivAt.fun_sum (u:=Finset.range k) fun j _ ↦ stepGrad_deriv ha hq j p)
  have he : gradientLog a q k =ᶠ[𝓝 p] fun z ↦ gradient zeroLog z+∑ j∈Finset.range k,stepGrad a q j z := by
    filter_upwards [hp.eventually (by norm_num)] with z hz
    exact gradient_formula ha hq hz k
  exact (hd.congr_of_eventuallyEq he).fderiv

theorem pr_norm (i : Fin 3) : ‖pr i‖≤1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro v
  simpa using PiLp.norm_apply_le v i

theorem numLin_norm (j : ℕ) : ‖numLin j‖≤(j:ℝ)+1 := by
  rw [numLin,norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (Nat.cast_nonneg _)]
  exact (mul_le_of_le_one_right (Nat.cast_nonneg _) (pr_norm 2)).trans (by linarith)

theorem denLin_norm (j : ℕ) : ‖denLin j‖≤2*((j:ℝ)+1) := by
  unfold denLin
  calc
    _≤‖pr 1‖+‖((j:ℝ)+1) • pr 2‖ := norm_sub_le _ _
    _≤1+((j:ℝ)+1) := by
      rw [norm_smul,Real.norm_of_nonneg (by positivity : 0≤(j:ℝ)+1)]
      exact add_le_add (pr_norm 1) (mul_le_of_le_one_right (by positivity) (pr_norm 2))
    _≤_ := by linarith [Nat.cast_nonneg (α:=ℝ) j]

theorem affGrad_norm (l : V→L[ℝ]ℝ) : ‖affGrad l‖≤‖l‖ := by
  unfold affGrad
  have h := l.adjoint.le_opNorm (1:ℝ)
  simpa using h

theorem rank_bound (l : V→L[ℝ]ℝ) : ‖l.smulRight (affGrad l)‖≤‖l‖^2 := by
  rw [ContinuousLinearMap.norm_smulRight_apply,sq]
  exact mul_le_mul_of_nonneg_left (affGrad_norm l) (norm_nonneg _)

def stepConst (a q : ℝ) := (a/2)⁻¹^2+5*(BBinomGrowingFace.threshold q)⁻¹^2

theorem stepHess_bound {a q : ℝ} (ha : 0<a) (hq : 0<q) (j : ℕ) (p : V) :
    ‖stepHess a q j p‖≤stepConst a q*((j:ℝ)+1)^2 := by
  have hA := ClippedLog.H_bound (half_pos ha) (alphaArg j p)
  have hN := ClippedLog.H_bound (BBinomGrowingFace.threshold_pos hq) (numArg j p)
  have hD := ClippedLog.H_bound (BBinomGrowingFace.threshold_pos hq) (denArg j p)
  have ha' := (rank_bound (pr 0)).trans (pow_le_pow_left₀ (norm_nonneg _) (pr_norm 0) 2)
  have hn := (rank_bound (numLin j)).trans (pow_le_pow_left₀ (norm_nonneg _) (numLin_norm j) 2)
  have hd := (rank_bound (denLin j)).trans (pow_le_pow_left₀ (norm_nonneg _) (denLin_norm j) 2)
  unfold stepHess
  calc
    _≤‖ClippedLog.H (a/2) (alphaArg j p) • (pr 0).smulRight (affGrad (pr 0))‖+
      ‖ClippedLog.H (BBinomGrowingFace.threshold q) (numArg j p) • (numLin j).smulRight (affGrad (numLin j))‖+
      ‖ClippedLog.H (BBinomGrowingFace.threshold q) (denArg j p) • (denLin j).smulRight (affGrad (denLin j))‖ :=
        (norm_sub_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _≤(a/2)⁻¹^2*1^2+(BBinomGrowingFace.threshold q)⁻¹^2*((j:ℝ)+1)^2+
      (BBinomGrowingFace.threshold q)⁻¹^2*(2*((j:ℝ)+1))^2 := by
      simp only [norm_smul,Real.norm_eq_abs]
      exact add_le_add (add_le_add (mul_le_mul hA ha' (norm_nonneg _) (sq_nonneg _))
        (mul_le_mul hN hn (norm_nonneg _) (sq_nonneg _))) (mul_le_mul hD hd (norm_nonneg _) (sq_nonneg _))
    _≤_ := by
      unfold stepConst
      have h : 1≤((j:ℝ)+1)^2 := one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) j])
      nlinarith only [mul_le_mul_of_nonneg_left h (sq_nonneg (a/2)⁻¹)]

def localTruth (a q : ℝ) : InteriorPoint V := ⟨univ,isOpen_univ,truth a q,mem_univ _⟩

theorem zeroHess_continuousAt {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) : ContinuousAt zeroHess p := by
  have h : ContDiffAt ℝ 1 (gradient zeroLog) p :=
    ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
      (hp.fderiv_right (m:=1) (by norm_num))
  exact h.continuousAt_fderiv (by norm_num)

theorem hessian_bound {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 zeroLog p) (k : ℕ) {C : ℝ} (hC : 0≤C) (hz : ‖zeroHess p‖≤C) :
    ‖hessian a q k p‖≤(C+stepConst a q)*((k:ℝ)+1)^3 := by
  rw [hessian_formula ha hq hp k]
  have hS : 0≤stepConst a q := by unfold stepConst; positivity
  have hs : ‖∑ j∈Finset.range k,stepHess a q j p‖≤stepConst a q*((k:ℝ)+1)^3 := by
    calc
      _≤∑ j∈Finset.range k,‖stepHess a q j p‖ := norm_sum_le _ _
      _≤∑ j∈Finset.range k,stepConst a q*((j:ℝ)+1)^2 :=
        Finset.sum_le_sum fun j _ ↦ stepHess_bound ha hq j p
      _≤∑ j∈Finset.range k,stepConst a q*((k:ℝ)+1)^2 := by
        apply Finset.sum_le_sum
        intro j hj
        have h : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
        gcongr
      _=stepConst a q*((k:ℝ)+1)^2*(k:ℝ) := by simp; ring
      _≤_ := by
        rw [show ((k:ℝ)+1)^3=((k:ℝ)+1)^2*((k:ℝ)+1) by ring,← mul_assoc]
        exact mul_le_mul_of_nonneg_left (by linarith) (by positivity)
  have hc : 1≤((k:ℝ)+1)^3 := one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k])
  have hC' := mul_le_mul_of_nonneg_left hc hC
  have h := (norm_add_le _ _).trans (add_le_add hz hs)
  linarith [hC']

theorem localLikelihood_exists {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    Nonempty (LocalLikelihood (ν:=BBinomGrowingFace.law a q) (localTruth a q)
      (ambientLog a q) (gradientLog a q) (hessian a q)) := by
  have he := (zero_smooth_truth ha hq).eventually (by norm_num)
  obtain ⟨r,hr,hball⟩ := Metric.nhds_basis_closedBall.mem_iff.mp he
  have hC : ContinuousOn zeroHess (Metric.closedBall (truth a q) r) :=
    fun p hp ↦ (zeroHess_continuousAt (hball hp)).continuousWithinAt
  obtain ⟨C,hC⟩ := (isCompact_closedBall (truth a q) r).bddAbove_image hC.norm
  have hC0 : 0≤C := (norm_nonneg _).trans (hC ⟨truth a q,Metric.mem_closedBall_self hr.le,rfl⟩)
  let B (k : ℕ) := (C+stepConst a q)*((k:ℝ)+1)^3
  have hB : Integrable B (BBinomGrowingFace.law a q) :=
    (BNBinomNegativeBinomialFace.truth_power_integrable ha (inv_pos.mpr hq) (by decide : (3:ℕ)≤6)).const_mul _
  refine ⟨⟨r,hr,subset_univ _,?_,?_,?_,fun _ _ ↦ Measurable.of_discrete,B,hB,?_⟩⟩
  · intro k p hp
    exact gradient_deriv ha hq (hball hp) k
  · intro k p hp
    exact (gradient_contDiffAt ha hq (hball hp) k).differentiableAt (by norm_num) |>.hasFDerivAt
  · intro k p hp
    exact (hessian_continuousAt ha hq (hball hp) k).continuousWithinAt
  · intro k p hp
    exact hessian_bound ha hq (hball hp) k hC0 (hC ⟨p,hp,rfl⟩)

end
end Asymptotics.BBinomFreeGrowingFace
end
