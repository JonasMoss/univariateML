module

public import UnivariateML.Family.TwoPieceSGED
public import UnivariateML.Family.LogisticInterval
public import UnivariateML.Family.SGEDLaplaceCheck
public import UnivariateML.Family.GammaRatioCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-skew GED above shape one

Three loss probes enclose both the unique join and the minimum loss.

## Deviations

Rational input conversion is external. The probes must avoid observations
and separate strictly. The joint checker requires nonconstant data.
-/

@[expose] public section
namespace UnivariateML.SGEDPowerCheck
open Set Real TwoPieceSGED Generic.ArbReplay Generic.RationalExp Generic.Binary64
open Logistic.Bounds
open SGEDLaplaceCheck (data Word)

variable {n : ℕ} {x : Fin n → ℚ} {p w q : ℚ}

private theorem convexLoss {p w : ℝ} (hp : 1 < p) (hw : w ∈ Ioo (0 : ℝ) 1)
    (hn : 0 < n) (x : Fin n → ℝ) :
    StrictConvexOn ℝ univ (weightedLoss x p w) := by
  refine ⟨convex_univ, ?_⟩
  intro m _ t _ hmt a b ha hb hab
  simp only [weightedLoss, smul_eq_mul, Finset.mul_sum, ← Finset.sum_add_distrib]
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
  intro i _
  have he : x i - (a * m + b * t) = a * (x i - m) + b * (x i - t) := by
    linear_combination -x i * hab
  rw [he]
  exact (powerPenalty_strictConvex hp hw).2 (mem_univ _) (mem_univ _)
    (fun h ↦ hmt (by linarith)) ha hb hab

theorem threePoint {f : ℝ → ℝ} {a b m : ℝ} (cv : ConvexOn ℝ univ f)
    (hm : IsMinOn f univ m) (ab : a < b)
    (l : f ((a + b) / 2) < f a) (r : f ((a + b) / 2) < f b) :
    m ∈ Icc a b ∧ 2*f ((a + b) / 2) - max (f a) (f b) ≤ f m := by
  have best : f m ≤ f ((a + b) / 2) := hm (mem_univ _)
  have seg (x y z : ℝ) (h : x ≤ y) (k : y ≤ z) : f y ≤ max (f x) (f z) :=
    cv.le_on_segment (mem_univ _) (mem_univ _) (by
      rw [segment_eq_Icc (h.trans k)]
      exact ⟨h,k⟩)
  have ha : a ≤ m := by
    by_contra! h
    exact (seg m a _ h.le (show a ≤ (a + b) / 2 by linarith)).not_gt
      (max_lt (best.trans_lt l) l)
  have hb : m ≤ b := by
    by_contra! h
    exact (seg _ b m (show (a + b) / 2 ≤ b by linarith) h.le).not_gt
      (max_lt r (best.trans_lt r))
  refine ⟨⟨ha,hb⟩,?_⟩
  have ub := seg a (a+b-m) b (by linarith) (by linarith)
  have mid := cv.2 (mem_univ m) (mem_univ (a+b-m)) (by norm_num : (0 : ℝ) ≤ 1/2)
    (by norm_num : (0 : ℝ) ≤ 1/2) (by norm_num)
  simp only [smul_eq_mul] at mid
  rw [show (1:ℝ)/2*m+1/2*(a+b-m) = (a + b) / 2 by ring] at mid
  linarith

abbrev Probe (n : ℕ) := Fin n → PowerBall

def Valid (x : Fin n → ℚ) (p w q : ℚ) (v : Probe n) :=
  ∀ i, (v i).Valid (|x i-q| / (if x i < q then w else 1-w)) p

def value (v : Probe n) := total (fun i ↦ (v i).value)

instance {v : Probe n} : Decidable (Valid x p w q v) := by unfold Valid; infer_instance

theorem Valid.sound {v : Probe n} (ok : Valid x p w q v) :
    (value v).Has (weightedLoss (data x) p w q) := by
  apply total_has
  intro i
  have h := PowerBall.sound (ok i)
  simp only [powerPenalty,data,sub_neg,Rat.cast_lt]
  split <;> rename_i hi <;> simpa only [hi, ite_true, ite_false, Rat.cast_div, Rat.cast_abs,
    Rat.cast_sub, Rat.cast_one] using h

structure Bracket (n : ℕ) where
  box : Box
  l : Probe n
  c : Probe n
  r : Probe n

def minimum (b : Bracket n) : Box :=
  ⟨2*(value b.c).lo - max (value b.l).hi (value b.r).hi, (value b.c).hi⟩

def Good (x : Fin n → ℚ) (p w : ℚ) (b : Bracket n) :=
  0 < n ∧ 1 < p ∧ 0 < w ∧ w < 1 ∧ b.box.lo < b.box.hi ∧
  Valid x p w b.box.lo b.l ∧ Valid x p w ((b.box.lo+b.box.hi)/2) b.c ∧
  Valid x p w b.box.hi b.r ∧ (value b.c).hi < (value b.l).lo ∧ (value b.c).hi < (value b.r).lo

variable {b : Bracket n}

instance : Decidable (Good x p w b) := by unfold Good; infer_instance

theorem Good.sound (ok : Good x p w b) :
    ∃ m, IsMinOn (weightedLoss (data x) p w) univ m ∧ b.box.Has m ∧
      (minimum b).Has (weightedLoss (data x) p w m) := by
  obtain ⟨hn,hp,hw,hw',ab,hl,hc,hr,l,r⟩ := ok
  have h : (1:ℝ) < p := by exact_mod_cast hp
  have j : (w:ℝ) ∈ Ioo (0 : ℝ) 1 := ⟨Rat.cast_pos.mpr hw,by exact_mod_cast hw'⟩
  obtain ⟨m,best⟩ := (heldWidth hn (data x) (zero_lt_one.trans h) j one_pos).2.1
  have opt : IsMinOn (weightedLoss (data x) p w) univ m := by
    intro d _
    have u : fixedSkewLogLik (data x) p w (d,1) ≤ fixedSkewLogLik (data x) p w (m,1) :=
      best (mem_univ d)
    rw [fixedSkew_profile j one_pos, fixedSkew_profile j one_pos] at u
    simpa using u
  have a := hl.sound
  have c := hc.sound
  have d := hr.sound
  simp only [Rat.cast_div,Rat.cast_add,Rat.cast_ofNat] at c
  obtain ⟨inside,low⟩ := threePoint (convexLoss h j hn _).convexOn opt
    (Rat.cast_lt.mpr ab) (c.2.trans_lt ((Rat.cast_lt.mpr l).trans_le a.1))
    (c.2.trans_lt ((Rat.cast_lt.mpr r).trans_le d.1))
  refine ⟨m,opt,inside,?_,(opt (mem_univ _)).trans c.2⟩
  simp only [minimum,Rat.cast_sub,Rat.cast_mul,Rat.cast_ofNat,Rat.cast_max]
  exact le_trans (sub_le_sub (mul_le_mul_of_nonneg_left c.1 (by norm_num))
    (max_le_max a.2 d.2)) low

def point (q : ℚ) : Box := ⟨q,q⟩

private theorem atPoint (q : ℚ) : (point q).Has q := ⟨le_rfl,le_rfl⟩

structure Ratio where
  box : Box
  gamma : GammaRatioCheck.Witness
  l : LogBall
  r : LogBall

def Ratio.OK (a d : ℚ) (g : Ratio) :=
  let z := GammaRatioCheck.value a d g.gamma
  GammaRatioCheck.Valid a d g.gamma ∧ g.l.Valid g.box.lo ∧ g.r.Valid g.box.hi ∧
    g.l.value.hi ≤ z.lo ∧ z.hi ≤ g.r.value.lo

instance {a d : ℚ} {g : Ratio} : Decidable (Ratio.OK a d g) := by unfold Ratio.OK; infer_instance

theorem Ratio.OK.sound {a d : ℚ} {g : Ratio} (h : Ratio.OK a d g) :
    g.box.Has (Gamma d / Gamma a) := by
  obtain ⟨ok,l,r,lo,hi⟩ := h
  have u := ok.sound
  have ht := div_pos (Gamma_pos_of_pos (Rat.cast_pos.mpr (ok.1.trans_le ok.2.1)))
    (Gamma_pos_of_pos (Rat.cast_pos.mpr ok.1))
  exact ⟨(Real.log_le_log_iff (Rat.cast_pos.mpr l.1) ht).mp
    ((LogBall.sound l).2.trans ((Rat.cast_le.mpr lo).trans u.1)),
    (Real.log_le_log_iff ht (Rat.cast_pos.mpr r.1)).mp
    (u.2.trans ((Rat.cast_le.mpr hi).trans (LogBall.sound r).1))⟩

noncomputable def shift (p w : ℝ) := halfMoment p * (1-2*w)

noncomputable def spread (p w : ℝ) :=
  √(Gamma (3/p) / Gamma (1/p) * (w^3+(1-w)^3) - shift p w ^ 2)

structure Moments where
  first : Ratio
  second : Ratio
  sd : Box

def offset (w : ℚ) (g : Moments) := product g.first.box (point (1-2*w))

def Moments.OK (p w : ℚ) (g : Moments) :=
  let v := diff (product g.second.box (point (w^3+(1-w)^3)))
    (product (offset w g) (offset w g))
  Ratio.OK (1/p) (2/p) g.first ∧ Ratio.OK (1/p) (3/p) g.second ∧
    0 < g.sd.lo ∧ 0 < g.sd.hi ∧ g.sd.lo^2 ≤ v.lo ∧ v.hi ≤ g.sd.hi^2

variable {g : Moments} {s : ℚ} {u v : ℕ}

instance : Decidable (Moments.OK p w g) := by unfold Moments.OK; infer_instance

theorem Moments.OK.sound (ok : Moments.OK p w g) :
    (offset w g).Has (shift p w) ∧ g.sd.Has (spread p w) ∧ 0 < spread p w := by
  obtain ⟨a,d,l,r,lo,hi⟩ := ok
  have h := product_has a.sound (atPoint (1-2*w))
  have t := diff_has (product_has d.sound (atPoint (w^3+(1-w)^3))) (product_has h h)
  simp only [Rat.cast_div,Rat.cast_one,Rat.cast_ofNat,Rat.cast_sub,Rat.cast_mul,
    Rat.cast_add,Rat.cast_pow] at h t
  have low := (Rat.cast_le (K := ℝ) |>.mpr lo).trans t.1
  have high := t.2.trans (Rat.cast_le.mpr hi)
  rw [Rat.cast_pow] at low high
  have left : (0 : ℝ) < g.sd.lo := Rat.cast_pos.mpr l
  have right : (0 : ℝ) < g.sd.hi := Rat.cast_pos.mpr r
  have lb := (Real.le_sqrt left.le ((sq_nonneg _).trans low)).mpr low
  have ub := (Real.sqrt_le_iff.mpr ⟨right.le,high⟩)
  unfold spread shift halfMoment offset
  rw [sq]
  exact ⟨h,⟨lb,ub⟩,left.trans_le lb⟩

def location (w : ℚ) (g : Moments) (m t : Box) :=
  diff m (product (offset w g) (product (point (-1)) t))

private theorem loc {m t : ℝ} {a d : Box} (ok : Moments.OK p w g) (hm : a.Has m)
    (ht : d.Has t) (h : Word 0 1 (location w g a d) u) :
    rounds (m + shift p w * t) u := by
  have e := diff_has hm (product_has ok.sound.1 (product_has (atPoint (-1)) ht))
  simpa using h.sound e

def Held (x : Fin n → ℚ) (p w s : ℚ) (b : Bracket n) (g : Moments) (u : ℕ) :=
  0 < s ∧ Good x p w b ∧ Moments.OK p w g ∧
    Word 0 1 (location w g b.box (product (point s) (Logistic.Bounds.inverse g.sd))) u

instance : Decidable (Held x p w s b g u) := by unfold Held; infer_instance

private theorem min_width {m t : ℝ} (ok : Good x p w b)
    (hm : IsMinOn (weightedLoss (data x) p w) univ m) (ht : 0 < t) :
    IsMaxOn (fun c ↦ fixedSkewLogLik (data x) p w (c,t)) univ m := by
  have hw : (w:ℝ) ∈ Ioo (0 : ℝ) 1 :=
    ⟨Rat.cast_pos.mpr ok.2.2.1,by exact_mod_cast ok.2.2.2.1⟩
  intro d _
  change fixedSkewLogLik _ _ _ (d,t) ≤ fixedSkewLogLik _ _ _ (m,t)
  rw [fixedSkew_profile hw ht, fixedSkew_profile hw ht]
  exact sub_le_sub_left (div_le_div_of_nonneg_right (hm (mem_univ d))
    (rpow_pos_of_pos ht _).le) _

theorem Held.correct (h : Held x p w s b g u) :
    let t := (s:ℝ) / spread p w
    0 < t ∧ ∃ m, (∀ c, IsMaxOn (fun z ↦ fixedSkewLogLik (data x) p w (z,t)) univ c ↔ c = m) ∧
      rounds (m + shift p w * t) u := by
  obtain ⟨hs,ok,hg,word⟩ := h
  intro t
  have ht : 0 < t := div_pos (Rat.cast_pos.mpr hs) hg.sound.2.2
  obtain ⟨m,hm,inside,_⟩ := ok.sound
  have hp : (1:ℝ) < p := by exact_mod_cast ok.2.1
  have hw : (w:ℝ) ∈ Ioo (0 : ℝ) 1 :=
    ⟨Rat.cast_pos.mpr ok.2.2.1,by exact_mod_cast ok.2.2.2.1⟩
  have uniq := (heldWidth ok.1 (data x) (zero_lt_one.trans hp) hw ht).2.2 hp
  have best := min_width ok hm ht
  refine ⟨ht,m,fun c ↦ ⟨fun hc ↦ uniq.unique hc best,fun e ↦ e.symm ▸ best⟩,?_⟩
  have box := product_has (atPoint s) (inverse_has hg.2.2.1 hg.sound.2.1)
  exact loc hg inside (by simpa only [t,div_eq_mul_inv] using box) word

structure Width where
  box : Box
  l : PowerBall
  r : PowerBall

def Width.OK (p : ℚ) (b : Bracket n) (t : Width) :=
  0 < t.box.lo ∧ 0 < t.box.hi ∧ t.l.Valid t.box.lo p ∧ t.r.Valid t.box.hi p ∧
    t.l.value.hi < p * (minimum b).lo / n ∧ p * (minimum b).hi / n < t.r.value.lo

variable {t : Width}
instance : Decidable (Width.OK p b t) := by unfold Width.OK; infer_instance

theorem Width.OK.sound {L : ℝ} (ok : Width.OK p b t) (hp : (0 : ℝ) < p)
    (hm : (minimum b).Has L) :
    0 < L ∧ t.box.Has (((p:ℝ)*L/n) ^ (p:ℝ)⁻¹) := by
  obtain ⟨a,d,l,r,lo,hi⟩ := ok
  have low := (PowerBall.sound l).2.trans_lt (Rat.cast_lt.mpr lo)
  have high := (Rat.cast_lt.mpr hi).trans_le (PowerBall.sound r).1
  simp only [Rat.cast_div,Rat.cast_mul,Rat.cast_natCast] at low high
  have ll := low.trans_le (div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left hm.1 hp.le) (Nat.cast_nonneg n))
  have rr := lt_of_le_of_lt (div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left hm.2 hp.le) (Nat.cast_nonneg n)) high
  have pos := (rpow_pos_of_pos (Rat.cast_pos.mpr a) (p:ℝ)).trans ll
  have hL : 0 < L := by
    by_contra! neg
    exact pos.not_ge (div_nonpos_of_nonpos_of_nonneg
      (mul_nonpos_of_nonneg_of_nonpos hp.le neg) (Nat.cast_nonneg n))
  have u := Real.rpow_le_rpow (rpow_pos_of_pos (Rat.cast_pos.mpr a) _).le ll.le (inv_pos.mpr hp).le
  have z := Real.rpow_le_rpow pos.le rr.le (inv_pos.mpr hp).le
  rw [Real.rpow_rpow_inv (Rat.cast_pos.mpr a).le hp.ne'] at u
  rw [Real.rpow_rpow_inv (Rat.cast_pos.mpr d).le hp.ne'] at z
  exact ⟨hL,u,z⟩

def Joint (x : Fin n → ℚ) (p w : ℚ) (b : Bracket n) (g : Moments) (t : Width) (u v : ℕ) :=
  (∃ i j, x i ≠ x j) ∧ Good x p w b ∧ Moments.OK p w g ∧ Width.OK p b t ∧
  Word 0 1 (location w g b.box t.box) u ∧ Word 0 1 (product g.sd t.box) v

instance : Decidable (Joint x p w b g t u v) := by unfold Joint; infer_instance

theorem Joint.correct (h : Joint x p w b g t u v) :
    ∃ m s : ℝ, 0 < s ∧
      (∀ z, z ∈ LocationScale.domain ∧ IsMaxOn (fixedSkewLogLik (data x) p w)
        LocationScale.domain z ↔ z = (m,s)) ∧
      rounds (m + shift p w * s) u ∧ rounds (spread p w * s) v := by
  obtain ⟨⟨i,j,ne⟩,ok,hg,ht,hu,hv⟩ := h
  obtain ⟨m,hm,inside,loss⟩ := ok.sound
  have hp : (1:ℝ) < p := by exact_mod_cast ok.2.1
  have pos := zero_lt_one.trans hp
  have hw : (w:ℝ) ∈ Ioo (0 : ℝ) 1 :=
    ⟨Rat.cast_pos.mpr ok.2.2.1,by exact_mod_cast ok.2.2.2.1⟩
  have nc : LocationScale.Nonconstant (data x) := ⟨i,j,by simpa [data] using ne⟩
  have uniq := (heldSkew_criterion ok.1 (data x) pos hw).2 nc hp
  obtain ⟨hL,box⟩ := ht.sound pos loss
  let s := ((p:ℝ)*weightedLoss (data x) p w m/n) ^ (p:ℝ)⁻¹
  have hs := scaleForLoss_max (n := n) (by exact_mod_cast ok.1) pos hL
  have best : IsMaxOn (fixedSkewLogLik (data x) p w) LocationScale.domain (m,s) := by
    rintro ⟨a,d⟩ hd
    have hd' : 0 < d := hd.2
    apply le_trans (show fixedSkewLogLik (data x) p w (a,d) ≤
      fixedSkewLogLik (data x) p w (m,d) from min_width ok hm hd' (mem_univ a))
    rw [fixedSkew_profile hw hd',fixedSkew_profile hw hs.1]
    exact hs.2 d hd'
  have hit : (m,s) ∈ LocationScale.domain ∧
      IsMaxOn (fixedSkewLogLik (data x) p w) LocationScale.domain (m,s) :=
    ⟨⟨mem_univ _,hs.1⟩,best⟩
  refine ⟨m,s,hs.1,fun z ↦ ⟨fun hz ↦ uniq.unique hz hit,fun e ↦ e.symm ▸ hit⟩,
    loc hg inside box hu,?_⟩
  simpa [s] using hv.sound (product_has hg.sound.2.1 box)

end UnivariateML.SGEDPowerCheck
