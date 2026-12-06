module

public import Asymptotics.Endpoint.TriangFaceGrid

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.Triang

/-! Finite-profile limits with an arbitrary diverging sample size.
These are the sequential limits from TriangFaceArgmax with the
sample size parameter generalized for compactness arguments. -/

theorem face_scaled_log_limit_size {N : ℕ → ℕ} (hN : Tendsto N atTop atTop) {x : ℕ → ℝ} {z : ℝ} (hx : Tendsto x atTop (𝓝 z)) :
    Tendsto (fun n : ℕ ↦ (N n:ℝ)*Real.log (1+x n/(N n:ℝ))) atTop (𝓝 z) := by
  let K := |z|+1
  have hK : 0<K := by dsimp [K]; positivity
  have hxK : ∀ᶠ n in atTop, |x n|≤K := by
    have h := hx.abs.eventually (Iio_mem_nhds (show |z|<K by dsimp [K]; linarith))
    exact h.mono fun n hn ↦ hn.le
  have hnInf : Tendsto (fun n ↦ (N n:ℝ)) atTop atTop := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hN
  have hlim : Tendsto (fun n : ℕ ↦ 2*K^2/(N n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using hnInf.inv_tendsto_atTop.const_mul (2*K^2)
  have herr : Tendsto (fun n : ℕ ↦ (N n:ℝ)*Real.log (1+x n/(N n:ℝ))-x n) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.2
    simp only [sub_zero,Real.norm_eq_abs]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ abs_nonneg _) ?_
    filter_upwards [hxK,hN.eventually (eventually_gt_atTop (0:ℕ)),hnInf.eventually (eventually_ge_atTop (2*K))] with n hxn hn hnK
    have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
    have hsmall : |x n/(N n:ℝ)|≤1/2 := by
      rw [abs_div,abs_of_pos hn']
      exact (div_le_iff₀ hn').mpr (by linarith)
    have h := face_log_remainder hsmall
    have h' := mul_le_mul_of_nonneg_left h hn'.le
    rw [show (N n:ℝ)*Real.log (1+x n/(N n:ℝ))-x n =
      (N n:ℝ)*(Real.log (1+x n/(N n:ℝ))-x n/(N n:ℝ)) by field_simp] 
    rw [abs_mul,abs_of_pos hn']
    apply h'.trans
    rw [abs_div,abs_of_pos hn',div_pow]
    have hh : |x n|^2≤K^2 := by
      exact pow_le_pow_left₀ (abs_nonneg _) hxn 2
    have hhh := div_le_div_of_nonneg_right hh (sq_nonneg (N n:ℝ))
    have hhhh := mul_le_mul_of_nonneg_left hhh (show 0≤(N n:ℝ)*2 by positivity)
    convert hhhh using 1 <;> field_simp
  have h := herr.add hx
  simpa only [zero_add,sub_add_cancel] using h

theorem faceLocal_tendsto_size {ι : Type*} (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hfeas : ∀ j∈S,0<U+Y j ∧ 0<U+V) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n))
      atTop (𝓝 (faceProfile S Y D V U)) := by
  have hdu := hu.div hd hD.ne'
  have hdv := hv.neg.div hd hD.ne'
  have hL := (face_scaled_log_limit_size hN hdu).neg.sub (face_scaled_log_limit_size hN hdv)
  have hsum : Tendsto (fun n ↦ ∑ j∈S,Real.log ((u n+y n j)/(u n+v n)))
      atTop (𝓝 (∑ j∈S,Real.log ((U+Y j)/(U+V)))) := by
    apply tendsto_finsetSum
    intro j hj
    have h := (hu.add (hy j hj)).div (hu.add hv) (hfeas j hj).2.ne'
    exact (Real.continuousAt_log (div_pos (hfeas j hj).1 (hfeas j hj).2).ne').tendsto.comp h
  have hn : Tendsto (fun n ↦ (N n:ℝ)) atTop atTop := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hN
  have hcorr : Tendsto (fun n ↦ ∑ j∈S,Real.log ((d n-v n/(N n:ℝ))/(d n-y n j/(N n:ℝ))))
      atTop (𝓝 (∑ j∈S,Real.log (D/D))) := by
    apply tendsto_finsetSum
    intro j hj
    have h1 := hd.sub (hv.mul hn.inv_tendsto_atTop)
    have h2 := hd.sub ((hy j hj).mul hn.inv_tendsto_atTop)
    have h1' : Tendsto (fun n ↦ d n-v n/(N n:ℝ)) atTop (𝓝 D) := by
      simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h1
    have h2' : Tendsto (fun n ↦ d n-y n j/(N n:ℝ)) atTop (𝓝 D) := by
      simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h2
    have h : Tendsto (fun n ↦ (d n-v n/(N n:ℝ))/(d n-y n j/(N n:ℝ))) atTop (𝓝 (D/D)) :=
      h1'.div h2' hD.ne' 
    exact (Real.continuousAt_log (div_pos hD hD).ne').tendsto.comp h
  rw [div_self hD.ne',Real.log_one,Finset.sum_const_zero] at hcorr
  have h := (hL.add hsum).add hcorr
  have he : -(U/D)-(-V/D)=(V-U)/D := by ring
  rw [he,add_zero] at h
  simpa only [faceLocal,faceProfile,neg_mul,Pi.neg_apply,Pi.sub_apply,Pi.add_apply,Pi.div_apply] using h

/-- The finite-window criterion excludes the infeasible wall for all
nonfirst modes. This is the nonuniform part of the local likelihood
limit, where the first log factor diverges downwards. -/
theorem faceLocal_wall_size {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {j₀ : ι} (hj₀ : j₀∈S) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hwall : U+Y j₀=0) (hgap : 0<U+V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n) :
    Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n)) atTop atBot := by
  have hdu := hu.div hd hD.ne'
  have hdv := hv.neg.div hd hD.ne'
  have hL := (face_scaled_log_limit_size hN hdu).neg.sub (face_scaled_log_limit_size hN hdv)
  have hn : Tendsto (fun n ↦ (N n:ℝ)) atTop atTop := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hN
  have hcorr : Tendsto (fun n ↦ ∑ j∈S,Real.log ((d n-v n/(N n:ℝ))/(d n-y n j/(N n:ℝ))))
      atTop (𝓝 0) := by
    have hC (j : ι) (hj : j∈S) :
      Tendsto (fun n ↦ Real.log ((d n-v n/(N n:ℝ))/(d n-y n j/(N n:ℝ)))) atTop (𝓝 0) := by
      have h1 := hd.sub (hv.mul hn.inv_tendsto_atTop)
      have h2 := hd.sub ((hy j hj).mul hn.inv_tendsto_atTop)
      have h1' : Tendsto (fun n ↦ d n-v n/(N n:ℝ)) atTop (𝓝 D) := by
        simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h1
      have h2' : Tendsto (fun n ↦ d n-y n j/(N n:ℝ)) atTop (𝓝 D) := by
        simpa only [Pi.mul_apply,Pi.inv_apply,Pi.sub_apply,div_eq_mul_inv,mul_zero,sub_zero] using h2
      have h := h1'.div h2' hD.ne'
      rw [div_self hD.ne'] at h
      simpa only [Function.comp_def,Pi.div_apply,Real.log_one] using (Real.continuousAt_log (by norm_num : (1:ℝ)≠0)).tendsto.comp h
    simpa using tendsto_finsetSum S hC
  have hsmooth := hL.add hcorr
  have he : -(U/D)-(-V/D)+0=(V-U)/D := by ring
  rw [he] at hsmooth
  have hratio0 : Tendsto (fun n ↦ (u n+y n j₀)/(u n+v n)) atTop (𝓝 0) := by
    have hh := (hu.add (hy j₀ hj₀)).div (hu.add hv) hgap.ne'
    rw [hwall,zero_div] at hh
    convert hh using 1
  have hratio : Tendsto (fun n ↦ (u n+y n j₀)/(u n+v n)) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨hratio0,?_⟩
    filter_upwards [hfeas] with n hfn
    have hh := hfn j₀ hj₀
    exact div_pos hh.1 (by linarith [hh.1,hh.2])
  have hdiv := Real.tendsto_log_nhdsGT_zero.comp hratio
  apply tendsto_atBot.mpr
  intro B
  filter_upwards [hfeas,hsmooth.eventually (Iio_mem_nhds (show (V-U)/D<(V-U)/D+1 by linarith)),
      hdiv.eventually (eventually_le_atBot (B-((V-U)/D+1)))] with n hf hs hbot
  have hsum : (∑ j∈S,Real.log ((u n+y n j)/(u n+v n)))≤
       Real.log ((u n+y n j₀)/(u n+v n)) := by
    have hden : 0<u n+v n := by linarith [(hf j₀ hj₀).1,(hf j₀ hj₀).2]
    have hnon (j : ι) (hj : j∈S.erase j₀) : Real.log ((u n+y n j)/(u n+v n))≤0 := by
      have h := hf j (Finset.mem_of_mem_erase hj)
      apply Real.log_nonpos (div_nonneg h.1.le hden.le)
      exact (div_le_one₀ hden).mpr (by linarith [h.2])
    have hh := Finset.sum_erase_add S (fun j ↦ Real.log ((u n+y n j)/(u n+v n))) hj₀
    rw [← hh]
    exact add_le_of_nonpos_left (Finset.sum_nonpos hnon)
  change -( (N n:ℝ)*Real.log (1+(u n/d n)/(N n:ℝ))) -
    (N n:ℝ)*Real.log (1+(-v n/d n)/(N n:ℝ)) +
    (∑ j∈S,Real.log ((d n-v n/(N n:ℝ))/(d n-y n j/(N n:ℝ)))) < (V-U)/D+1 at hs
  change Real.log ((u n+y n j₀)/(u n+v n))≤B-((V-U)/D+1) at hbot
  unfold faceLocal
  linarith only [hs,hbot,hsum]

theorem faceLocal_profile_limit_size {ι : Type*} [DecidableEq ι] (S : Finset ι)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (hS : S.Nonempty) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u v : ℕ → ℝ} {D U V : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hv : Tendsto v atTop (𝓝 V)) (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ j∈S,Y j<V)
    (hfeas : ∀ᶠ n in atTop, ∀ j∈S,0<u n+y n j ∧ y n j≤v n)
    (hcomp : ∀ w : ℝ, (∀ j∈S,-Y j<w) → ∀ᶠ n in atTop,
      faceLocal S (y n) (d n) w (v n) (N n)≤faceLocal S (y n) (d n) (u n) (v n) (N n)) :
    (∀ j∈S,-Y j<U) ∧ faceProfileScore S Y V U=1/D ∧
      Tendsto (fun n ↦ faceLocal S (y n) (d n) (u n) (v n) (N n))
        atTop (𝓝 (faceProfile S Y D V U)) := by
  obtain ⟨w,⟨hw,hwroot⟩,hwuniq⟩ := faceProfile_root S hS Y hD hY
  have hfeas0 (j : ι) (hj : j∈S) : 0≤U+Y j :=
    le_of_tendsto_of_tendsto tendsto_const_nhds (hu.add (hy j hj))
      (hfeas.mono fun n h ↦ (h j hj).1.le)
  have hwfeas (j : ι) (hj : j∈S) : 0<w+Y j ∧ 0<w+V := by
    constructor <;> linarith [hw j hj,hY j hj]
  have hwlim := faceLocal_tendsto_size S hN hD hd (tendsto_const_nhds (x:=w)) hv hy hwfeas
  have hU (j : ι) (hj : j∈S) : -Y j<U := by
    by_contra! h
    have hz : U+Y j=0 := by linarith [hfeas0 j hj]
    have hgap : 0<U+V := by linarith [hY j hj]
    have hh := faceLocal_wall_size S hN hj hD hd hu hv hy hz hgap hfeas
    have hbad := (hcomp w hw).and
      ((hwlim.eventually (Ioi_mem_nhds (show faceProfile S Y D V w-1<faceProfile S Y D V w by linarith))).and
        (hh.eventually (eventually_le_atBot (faceProfile S Y D V w-1))))
    obtain ⟨n,hn,hlo,hhi⟩ := hbad.exists
    linarith
  have hUfeas (j : ι) (hj : j∈S) : 0<U+Y j ∧ 0<U+V := by
    constructor <;> linarith [hU j hj,hY j hj]
  have hUlim := faceLocal_tendsto_size S hN hD hd hu hv hy hUfeas
  have hcmp := le_of_tendsto_of_tendsto hwlim hUlim (hcomp w hw)
  have he : U=w := by
    by_contra h
    exact (not_lt_of_ge hcmp) (faceProfile_strict_max S hS Y hY hw hU hwroot h)
  exact ⟨hU,by rw [he]; exact hwroot,hUlim⟩



/-- A competitive finite-array fit has no spurious limiting profile:
each bounded cluster point has the winning candidate and its root. -/
theorem faceLocal_cluster_winner {ι : Type*} [Fintype ι] [DecidableEq ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u : ℕ → ℝ} {D U : ℝ} {N : ℕ → ℕ}
    (hN : Tendsto N atTop atTop) (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D)) (hu : Tendsto u atTop (𝓝 U))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (i i₀ : ι)
    (huniq : ∀ j,j≠i₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S i₀) Y D (Y i₀) (faceRoot (S i₀) Y D (Y i₀)))
    (hfeas : ∀ᶠ n in atTop, -y n i≤u n ∧
      ∀ j∈S i,0<u n+y n j ∧ y n j≤y n i)
    (hcomp : ∀ j, ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (d n) (faceRoot (S j) (y n) (d n) (y n j))
        (y n j) (N n) ≤ faceLocal (S i) (y n) (d n) (u n) (y n i) (N n)) :
    i=i₀ ∧ U=faceRoot (S i₀) Y D (Y i₀) := by
  have htrial (j : ι) : Tendsto (fun n ↦ faceLocal (S j) (y n) (d n)
      (faceRoot (S j) (y n) (d n) (y n j)) (y n j) (N n)) atTop
      (𝓝 (faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)))) := by
    by_cases hs : (S j).Nonempty
    · have hr := faceRoot_tendsto (S j) hs hD (hY j) hd (hy j) (fun k _ ↦ hy k)
      apply faceLocal_tendsto_size (S j) hN hD hd hr (hy j) (fun k _ ↦ hy k)
      intro k hk
      have h := (faceRoot_spec (S j) hs Y hD (hY j)).1 k hk
      exact ⟨by linarith,by linarith [hY j k hk]⟩
    · have he := Finset.not_nonempty_iff_eq_empty.mp hs
      have hr : Tendsto (fun n ↦ faceRoot (S j) (y n) (d n) (y n j)) atTop
          (𝓝 (faceRoot (S j) Y D (Y j))) := by
        simp only [he,faceRoot,Finset.not_nonempty_empty,false_and]
        exact (hy j).neg
      exact faceLocal_tendsto_size (S j) hN hD hd hr (hy j) (fun k _ ↦ hy k)
        (by simp [he])
  have hfeas0 (j : ι) (hj : j∈S i) : 0≤U+Y j :=
    le_of_tendsto_of_tendsto tendsto_const_nhds (hu.add (hy j))
      (hfeas.mono fun n h ↦ (h.2 j hj).1.le)
  have hU (j : ι) (hj : j∈S i) : -Y j<U := by
    by_contra! h
    have hz : U+Y j=0 := by linarith [hfeas0 j hj]
    have hgap : 0<U+Y i := by linarith [hY i j hj]
    have hh := faceLocal_wall_size (S i) hN hj hD hd hu (hy i)
      (fun k _ ↦ hy k) hz hgap (hfeas.mono fun _ h ↦ h.2)
    have hlo := (htrial i).eventually (Ioi_mem_nhds
      (show faceProfile (S i) Y D (Y i) (faceRoot (S i) Y D (Y i))-1 <
        faceProfile (S i) Y D (Y i) (faceRoot (S i) Y D (Y i)) by linarith))
    have hhi := hh.eventually (eventually_le_atBot
      (faceProfile (S i) Y D (Y i) (faceRoot (S i) Y D (Y i))-1))
    obtain ⟨n,hc,hl,hh⟩ := ((hcomp i).and (hlo.and hhi)).exists
    linarith
  have hfit := faceLocal_tendsto_size (S i) hN hD hd hu (hy i) (fun k _ ↦ hy k)
    (fun j hj ↦ ⟨by linarith [hU j hj],by linarith [hU j hj,hY i j hj]⟩)
  have hcmp (j : ι) := le_of_tendsto_of_tendsto (htrial j) hfit (hcomp j)
  have hroot : U=faceRoot (S i) Y D (Y i) := by
    by_cases hs : (S i).Nonempty
    · have hr := faceRoot_spec (S i) hs Y hD (hY i)
      by_contra h
      have hstrict := faceProfile_strict_max (S i) hs Y (hY i) hr.1 hU hr.2 h
      exact (not_lt_of_ge (hcmp i)) hstrict
    · have hn : -Y i≤U := le_of_tendsto_of_tendsto (hy i).neg hu
        (hfeas.mono fun _ h ↦ h.1)
      have he := Finset.not_nonempty_iff_eq_empty.mp hs
      have hc := hcmp i
      simp only [he,faceRoot,Finset.not_nonempty_empty,false_and,faceProfile,
        Finset.sum_empty,add_zero,dif_neg (by simp : ¬False)] at hc ⊢
      have hh := (div_le_div_iff_of_pos_right hD).mp hc
      linarith
  have hi : i=i₀ := by
    by_contra h
    have hc := hcmp i₀
    rw [hroot] at hc
    exact (not_lt_of_ge hc) (huniq i h)
  exact ⟨hi,hi ▸ hroot⟩

/-- Compact competitive fits on a matched finite configuration converge
to the unique profile root, with eventual equality of the winner index.
The sample size can vary along any diverging sequence. -/
theorem faceLocal_competitive_winner {ι : Type*} [Fintype ι] [DecidableEq ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d u : ℕ → ℝ} {D R : ℝ} {N : ℕ → ℕ}
    (hN : Tendsto N atTop atTop) (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (k : ℕ → ι) (i₀ : ι)
    (huniq : ∀ j,j≠i₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S i₀) Y D (Y i₀) (faceRoot (S i₀) Y D (Y i₀)))
    (hb : ∀ᶠ n in atTop,u n∈Icc (-R) R)
    (hfeas : ∀ᶠ n in atTop, -y n (k n)≤u n ∧
      ∀ j∈S (k n),0<u n+y n j ∧ y n j≤y n (k n))
    (hcomp : ∀ j, ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (d n) (faceRoot (S j) (y n) (d n) (y n j))
        (y n j) (N n) ≤ faceLocal (S (k n)) (y n) (d n) (u n) (y n (k n)) (N n)) :
    (∀ᶠ n in atTop,k n=i₀) ∧
      Tendsto u atTop (𝓝 (faceRoot (S i₀) Y D (Y i₀))) := by
  have hcluster (i : ι) (A : Set ℝ) (hA : IsClosed A)
      (hf : ∃ᶠ n in atTop,k n=i ∧ u n∈A) :
      i=i₀ ∧ faceRoot (S i₀) Y D (Y i₀)∈A := by
    have hf' : ∃ᶠ n in atTop,k n=i ∧ u n∈Icc (-R) R ∩ A := by
      exact (hf.and_eventually hb).mono fun _ h ↦ ⟨h.1.1,h.2,h.1.2⟩
    obtain ⟨φ,hφ,hφp⟩ := extraction_of_frequently_atTop hf'
    have hφb : ∃ᶠ n in atTop,(u ∘ φ) n∈Icc (-R) R ∩ A :=
      Frequently.of_forall fun n ↦ (hφp n).2
    obtain ⟨U,hU,ψ,hψ,hu⟩ := (isCompact_Icc.inter_right hA).isSeqCompact.subseq_of_frequently_in hφb
    let σ := φ ∘ ψ
    have hσ : Tendsto σ atTop atTop := (hφ.comp hψ).tendsto_atTop
    have hk (n : ℕ) : k (σ n)=i := (hφp (ψ n)).1
    have hu' : Tendsto (fun n ↦ u (σ n)) atTop (𝓝 U) := by
      exact hu.congr fun _ ↦ rfl
    have hc := faceLocal_cluster_winner S (hN.comp hσ) hD (hd.comp hσ)
      hu' (fun j ↦ (hy j).comp hσ) hY i i₀ huniq
      ((hσ.eventually hfeas).mono fun n h ↦ by simpa only [Function.comp_apply,hk] using h)
      (fun j ↦ (hσ.eventually (hcomp j)).mono fun n h ↦ by
        simpa only [Function.comp_apply,hk] using h)
    exact ⟨hc.1,hc.2 ▸ hU.2⟩
  have hk : ∀ᶠ n in atTop,k n=i₀ := by
    by_contra h
    have hf : ∃ᶠ n in atTop,∃ i : ι,k n=i ∧ i≠i₀ :=
      (not_eventually.mp h).mono fun n hn ↦ ⟨k n,rfl,hn⟩
    obtain ⟨i,hi⟩ := frequently_exists.mp hf
    have hne : i≠i₀ := hi.exists.choose_spec.2
    exact hne (hcluster i univ isClosed_univ (hi.mono fun _ h ↦ ⟨h.1,mem_univ _⟩)).1
  refine ⟨hk,?_⟩
  apply Metric.tendsto_nhds.2
  intro ε hε
  by_contra h
  have hf : ∃ᶠ n in atTop,k n=i₀ ∧ u n∈ (Metric.ball
      (faceRoot (S i₀) Y D (Y i₀)) ε)ᶜ :=
    ((not_eventually.mp h).and_eventually hk).mono fun _ h ↦ ⟨h.2,by simpa only
      [mem_compl_iff,Metric.mem_ball] using h.1⟩
  have hc := (hcluster i₀ _ Metric.isOpen_ball.isClosed_compl hf).2
  exact hc (Metric.mem_ball_self hε)

/-- The finite-window criterion is exactly the log likelihood ratio
holding the lower endpoint fixed, not just an asymptotic surrogate. -/
theorem faceLocal_eq_log_ratio {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a B u v : ℝ}
    (ha : a<B-v/(n:ℝ)) (hb : B-v/(n:ℝ)≤B+u/(n:ℝ)) (hB : a<B)
    (hx : ∀ i,a<x i ∧ x i≤B+u/(n:ℝ) ∧ x i≤B)
    (hright : ∀ i,B-v/(n:ℝ)<x i → x i<B+u/(n:ℝ)) :
    faceLocal (Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) u v n =
    Real.log (likelihood x (a,B+u/(n:ℝ),B-v/(n:ℝ)) / likelihood x (a,B,B)) := by
  classical
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hd : 0<B-a := sub_pos.mpr hB
  have h1 : 0<B+u/(n:ℝ)-a := sub_pos.mpr (ha.trans_le hb)
  have h2 : 0<B-v/(n:ℝ)-a := sub_pos.mpr ha
  have hL : 0<1+(u/(B-a))/(n:ℝ) := by
    have he : 1+(u/(B-a))/(n:ℝ)=(B+u/(n:ℝ)-a)/(B-a) := by
      field_simp [hn'.ne',hd.ne'] <;> ring
    rw [he]
    positivity
  have hR : 0<1+(-v/(B-a))/(n:ℝ) := by
    have he : 1+(-v/(B-a))/(n:ℝ)=(B-v/(n:ℝ)-a)/(B-a) := by
      field_simp [hn'.ne',hd.ne'] <;> ring
    rw [he]
    positivity
  let f (i : Fin n) := if B-v/(n:ℝ)<x i then
    ((B+u/(n:ℝ)-x i)/(B+u/(n:ℝ)-(B-v/(n:ℝ))))*
      ((B-v/(n:ℝ)-a)/(x i-a)) else 1
  have hf (i : Fin n) : 0<f i := by
    by_cases hi : B-v/(n:ℝ)<x i
    · simp only [f,if_pos hi]
      exact mul_pos (div_pos (sub_pos.mpr (hright i hi))
        (sub_pos.mpr (hi.trans (hright i hi)))) (div_pos h2 (sub_pos.mpr (hx i).1))
    · simp [f,hi]
  rw [edge_likelihood_ratio x ha hb hB hx]
  change _ = Real.log (((B-a)^2/((B+u/(n:ℝ)-a)*(B-v/(n:ℝ)-a)))^n * ∏ i,f i)
  have hmul : (B-a)^2/((B+u/(n:ℝ)-a)*(B-v/(n:ℝ)-a)) =
      (1+(u/(B-a))/(n:ℝ))⁻¹*(1+(-v/(B-a))/(n:ℝ))⁻¹ := by
    field_simp [hn'.ne',hd.ne',h1.ne',h2.ne',hL.ne',hR.ne']
    <;> ring
  rw [hmul,Real.log_mul (pow_ne_zero _ (mul_ne_zero (inv_ne_zero hL.ne') (inv_ne_zero hR.ne')))
    (Finset.prod_ne_zero_iff.mpr fun i _ ↦ (hf i).ne'),Real.log_pow,
    Real.log_mul (inv_ne_zero hL.ne') (inv_ne_zero hR.ne'),Real.log_inv,Real.log_inv,
    Real.log_prod (fun i _ ↦ (hf i).ne')]
  have he (i : Fin n) (hi : B-v/(n:ℝ)<x i) :
      Real.log (f i) = Real.log ((u+(n:ℝ)*(B-x i))/(u+v))+
        Real.log (((B-a)-v/(n:ℝ))/((B-a)-(n:ℝ)*(B-x i)/(n:ℝ))) := by
    have hden : 0<B+u/(n:ℝ)-(B-v/(n:ℝ)) := sub_pos.mpr (hi.trans (hright i hi))
    have huv : 0<u+v := by
      have h := mul_pos hden hn'
      field_simp [hn'.ne'] at h
      linarith
    simp only [f,if_pos hi]
    rw [Real.log_mul (div_ne_zero (sub_pos.mpr (hright i hi)).ne' hden.ne')
      (div_ne_zero h2.ne' (sub_pos.mpr (hx i).1).ne')]
    congr 1
    · congr 1
      field_simp [hn'.ne',hden.ne',huv.ne']
      <;> ring
    · congr 1
      have hden' : (B-a)-(n:ℝ)*(B-x i)/(n:ℝ)=x i-a := by
        field_simp [hn'.ne'] <;> ring
      rw [hden']
      ring
  have hsum : (∑ i,Real.log (f i)) =
      ∑ i ∈ Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i),
        (Real.log ((u+(n:ℝ)*(B-x i))/(u+v))+
        Real.log (((B-a)-v/(n:ℝ))/((B-a)-(n:ℝ)*(B-x i)/(n:ℝ)))) := by
    rw [Finset.sum_filter]
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : B-v/(n:ℝ)<x i
    · rw [if_pos hi,he i hi]
    · simp [f,hi]
  rw [hsum,Finset.sum_add_distrib]
  unfold faceLocal
  ring

/-- Relabel a finite predecessor set using the exact matched window. -/
theorem faceLocal_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) (d u v : ℝ) (n : ℕ) :
    faceLocal (S.map e) y d u v n=faceLocal S (y ∘ e) d u v n := by
  simp only [faceLocal,Finset.sum_map,Function.comp_apply]

/-- A global maximizer's exact local criterion dominates every feasible
trial with the same lower endpoint. All hypotheses are finite-sample
support constraints. -/
theorem faceLocal_max_compare {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a B u v w z : ℝ}
    (ha : a<B-v/(n:ℝ)) (hb : B-v/(n:ℝ)≤B+u/(n:ℝ))
    (hB : a<B) (hx : ∀ i,a<x i ∧ x i≤B)
    (hfit : ∀ i,x i≤B+u/(n:ℝ))
    (hfit' : ∀ i,B-v/(n:ℝ)<x i → x i<B+u/(n:ℝ))
    (htrial : a<B-z/(n:ℝ) ∧ B-z/(n:ℝ)≤B+w/(n:ℝ))
    (htrial' : ∀ i,x i≤B+w/(n:ℝ))
    (htrial'' : ∀ i,B-z/(n:ℝ)<x i → x i<B+w/(n:ℝ))
    (hm : IsMaxOn (likelihood x) domain (a,B+u/(n:ℝ),B-v/(n:ℝ))) :
    faceLocal (Finset.univ.filter (fun i ↦ B-z/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) w z n ≤
    faceLocal (Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) u v n := by
  rw [faceLocal_eq_log_ratio hn x htrial.1 htrial.2 hB
    (fun i ↦ ⟨(hx i).1,htrial' i,(hx i).2⟩) htrial'',
    faceLocal_eq_log_ratio hn x ha hb hB (fun i ↦ ⟨(hx i).1,hfit i,(hx i).2⟩) hfit']
  have hbase : 0<likelihood x (a,B,B) := by
    unfold likelihood
    apply Finset.prod_pos
    intro i _
    rw [collision_right_density hB (hx i).1.le (hx i).2]
    have h1 := sub_pos.mpr hB
    have h2 := sub_pos.mpr (hx i).1
    positivity
  have htrialpos : 0<likelihood x (a,B+w/(n:ℝ),B-z/(n:ℝ)) := by
    unfold likelihood
    apply Finset.prod_pos
    intro i _
    by_cases hi : B-z/(n:ℝ)<x i
    · rw [falling_correction htrial.1 (hi.trans (htrial'' i hi)) hi (htrial' i)]
      have h1 := sub_pos.mpr (htrial.1.trans_le htrial.2)
      have h2 := sub_pos.mpr htrial.1
      have h3 := sub_pos.mpr (hx i).1
      have h4 := sub_pos.mpr (htrial'' i hi)
      have h5 := sub_pos.mpr (hi.trans (htrial'' i hi))
      positivity
    · rw [rising_density htrial.1 htrial.2 (hx i).1.le (le_of_not_gt hi)]
      have h1 := sub_pos.mpr (htrial.1.trans_le htrial.2)
      have h2 := sub_pos.mpr htrial.1
      have h3 := sub_pos.mpr (hx i).1
      positivity
  apply Real.log_le_log (div_pos htrialpos hbase)
  apply div_le_div_of_nonneg_right _ hbase.le
  exact hm (show (a,B+w/(n:ℝ),B-z/(n:ℝ))∈domain from
    ⟨htrial.1.trans_le htrial.2,htrial.1.le,htrial.2⟩)

/-- Exact correspondence of predecessors under a matched sample window. -/
theorem faceSample_predecessors {n : ℕ} {ι : Type*} [Fintype ι]
    (x : Fin n → ℝ) (e : ι ↪ Fin n) (Y : ι → ℝ) (j : ι)
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ i,x (e j)<x i → ∃ k,e k=i) :
    (Finset.univ.filter (fun i ↦ Y i<Y j)).map e =
      Finset.univ.filter (fun i ↦ x (e j)<x i) := by
  classical
  ext i
  simp only [Finset.mem_map,Finset.mem_filter,Finset.mem_univ,true_and]
  constructor
  · rintro ⟨k,hk,rfl⟩
    exact (hord k j).mp hk
  · intro hi
    obtain ⟨k,rfl⟩ := hcover i hi
    exact ⟨k,(hord k j).mpr hi,rfl⟩

/-- A matched trial root is an actual feasible triangular parameter. -/
theorem faceSample_trial_feasible {n : ℕ} (hn : 0<n)
    {ι : Type*} [Fintype ι] (x : Fin n → ℝ) (e : ι ↪ Fin n)
    (Y : ι → ℝ) (j : ι) {a B : ℝ} (hB : a<B)
    (hx : ∀ i,a<x i)
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ i,x (e j)<x i → ∃ k,e k=i) :
    let S := Finset.univ.filter (fun i ↦ Y i<Y j)
    let y i := (n:ℝ)*(B-x (e i))
    let w := faceRoot S y (B-a) (y j)
    a<B-y j/(n:ℝ) ∧ B-y j/(n:ℝ)≤B+w/(n:ℝ) ∧
      (∀ i,x i≤B+w/(n:ℝ)) ∧
      (∀ i,B-y j/(n:ℝ)<x i → x i<B+w/(n:ℝ)) := by
  classical
  let S := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y i := (n:ℝ)*(B-x (e i))
  let w := faceRoot S y (B-a) (y j)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hc : B-y j/(n:ℝ)=x (e j) := by
    dsimp [y]
    field_simp
    <;> ring
  change a<B-y j/(n:ℝ) ∧ B-y j/(n:ℝ)≤B+w/(n:ℝ) ∧
      (∀ i,x i≤B+w/(n:ℝ)) ∧
      (∀ i,B-y j/(n:ℝ)<x i → x i<B+w/(n:ℝ))
  rw [hc]
  have hY (i : ι) (hi : i∈S) : y i<y j := by
    have h := (hord i j).mp (Finset.mem_filter.mp hi).2
    unfold y
    exact mul_lt_mul_of_pos_left (by linarith) hn'
  have hmode : x (e j)≤B+w/(n:ℝ) := by
    by_cases hs : S.Nonempty
    · obtain ⟨i,hi⟩ := hs
      have hr := (faceRoot_spec S ⟨i,hi⟩ y (sub_pos.mpr hB) hY).1 i hi
      have hh : -y j<w := by linarith [hY i hi]
      dsimp [y] at hh
      have h := (lt_div_iff₀ hn').2 (show (x (e j)-B)*(n:ℝ)<w by linarith)
      linarith
    · have h : w = -y j := by simp [w,faceRoot,hs]
      rw [h]
      rw [neg_div,← sub_eq_add_neg,hc]
  have hright (i : Fin n) (hi : x (e j)<x i) : x i<B+w/(n:ℝ) := by
    obtain ⟨k,rfl⟩ := hcover i hi
    have hk : k∈S := Finset.mem_filter.mpr ⟨Finset.mem_univ _,(hord k j).mpr hi⟩
    have hr := (faceRoot_spec S ⟨k,hk⟩ y (sub_pos.mpr hB) hY).1 k hk
    change -((n:ℝ)*(B-x (e k)))<w at hr
    have hh := (lt_div_iff₀ hn').2 (show (x (e k)-B)*(n:ℝ)<w by linarith)
    linarith
  exact ⟨hx _,hmode,fun i ↦ if h : x (e j)<x i then (hright i h).le else
    (le_of_not_gt h).trans hmode,hright⟩

/-- The global fit dominates all matched trial roots. This removes the
comparison hypothesis in the deterministic compactness theorem. -/
theorem faceSample_compare {n : ℕ} (hn : 0<n) {ι : Type*} [Fintype ι]
    (x : Fin n → ℝ) (e : ι ↪ Fin n) (Y : ι → ℝ) (k j : ι)
    {a B U : ℝ} (hB : a<B) (hA : a<x (e k))
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ j i,x (e j)<x i → ∃ k,e k=i)
    (hx : ∀ i,a<x i ∧ x i≤B ∧ x i≤U)
    (hfit : ∀ i,x (e k)<x i → x i<U)
    (hm : IsMaxOn (likelihood x) domain (a,U,x (e k))) :
    let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
    let y i := (n:ℝ)*(B-x (e i))
    faceLocal (S j) y (B-a) (faceRoot (S j) y (B-a) (y j)) (y j) n ≤
      faceLocal (S k) y (B-a) ((n:ℝ)*(U-B)) (y k) n := by
  classical
  let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y i := (n:ℝ)*(B-x (e i))
  let u := (n:ℝ)*(U-B)
  let w := faceRoot (S j) y (B-a) (y j)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hc (j : ι) : B-y j/(n:ℝ)=x (e j) := by
    dsimp [y]
    field_simp
    <;> ring
  have hu : B+u/(n:ℝ)=U := by
    dsimp [u]
    field_simp
    <;> ring
  have ht := faceSample_trial_feasible hn x e Y j hB (fun i ↦ (hx i).1) hord (hcover j)
  change a<B-y j/(n:ℝ) ∧ B-y j/(n:ℝ)≤B+w/(n:ℝ) ∧
    (∀ i,x i≤B+w/(n:ℝ)) ∧
    (∀ i,B-y j/(n:ℝ)<x i → x i<B+w/(n:ℝ)) at ht
  have hcmp := faceLocal_max_compare hn x (show a<B-y k/(n:ℝ) by rwa [hc])
    (show B-y k/(n:ℝ)≤B+u/(n:ℝ) by rw [hc,hu]; exact (hx (e k)).2.2)
    hB (fun i ↦ ⟨(hx i).1,(hx i).2.1⟩)
    (show ∀ i,x i≤B+u/(n:ℝ) by simpa only [hu] using fun i ↦ (hx i).2.2)
    (show ∀ i,B-y k/(n:ℝ)<x i → x i<B+u/(n:ℝ) by simpa only [hc,hu] using hfit)
    ⟨ht.1,ht.2.1⟩ ht.2.2.1 ht.2.2.2
    (show IsMaxOn (likelihood x) domain (a,B+u/(n:ℝ),B-y k/(n:ℝ)) by rwa [hu,hc])
  rw [hc,hc,← faceSample_predecessors x e Y j hord (hcover j),
    ← faceSample_predecessors x e Y k hord (hcover k),faceLocal_map,faceLocal_map] at hcmp
  exact hcmp

/-- Deterministic transfer from matched windows of actual global fits.
All comparisons are proved by feasibility of the trial parameters. -/
theorem faceSample_matched_limit {ι : Type*} [Fintype ι] [DecidableEq ι]
    (Y : ι → ℝ) (hY : Function.Injective Y)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (x : ∀ n,Fin (N n) → ℝ) (e : ∀ n,ι ↪ Fin (N n))
    {a U : ℕ → ℝ} {A B R : ℝ} (hAB : A<B)
    (ha : Tendsto a atTop (𝓝 A))
    (hy : ∀ j,Tendsto (fun n ↦ (N n:ℝ)*(B-x n (e n j))) atTop (𝓝 (Y j)))
    (k : ℕ → ι) (j₀ : ι)
    (huniq : let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
      ∀ j,j≠j₀ → faceProfile (S j) Y (B-A) (Y j) (faceRoot (S j) Y (B-A) (Y j)) <
        faceProfile (S j₀) Y (B-A) (Y j₀) (faceRoot (S j₀) Y (B-A) (Y j₀)))
    (hb : ∀ᶠ n in atTop,(N n:ℝ)*(U n-B)∈Icc (-R) R)
    (hcover : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ k,e n k=i)
    (hfit : ∀ᶠ n in atTop,
      (∀ i,a n<x n i ∧ x n i≤B ∧ x n i≤U n) ∧
      (∀ i,x n (e n (k n))<x n i → x n i<U n) ∧
      IsMaxOn (likelihood (x n)) domain (a n,U n,x n (e n (k n)))) :
    (∀ᶠ n in atTop,k n=j₀) ∧
      Tendsto (fun n ↦ (N n:ℝ)*(U n-B)) atTop
        (𝓝 (faceRoot (Finset.univ.filter (fun i ↦ Y i<Y j₀)) Y (B-A) (Y j₀))) := by
  let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y n j := (N n:ℝ)*(B-x n (e n j))
  have hpos := hN.eventually (eventually_gt_atTop (0:ℕ))
  have hBA := ha.eventually (Iio_mem_nhds hAB)
  have hord : ∀ᶠ n in atTop, ∀ i j,Y i<Y j ↔ x n (e n j)<x n (e n i) := by
    apply eventually_all.mpr
    intro i
    apply eventually_all.mpr
    intro j
    rcases eq_or_ne i j with rfl|h
    · exact Eventually.of_forall fun _ ↦ by simp
    · rcases lt_or_gt_of_ne (fun he ↦ h (hY he)) with hij|hji
      · filter_upwards [hpos,(hy i).eventually_lt (hy j) hij] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_true hij (by linarith)
      · filter_upwards [hpos,(hy j).eventually_lt (hy i) hji] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_false (not_lt_of_ge hji.le) (by linarith)
  have hfeas : ∀ᶠ n in atTop,-y n (k n)≤(N n:ℝ)*(U n-B) ∧
      ∀ j∈S (k n),0<(N n:ℝ)*(U n-B)+y n j ∧ y n j≤y n (k n) := by
    filter_upwards [hfit,hord,hpos] with n hf ho hn
    have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
    constructor
    · dsimp [y]
      nlinarith [(hf.1 (e n (k n))).2.2]
    · intro j hj
      have hh := (ho j (k n)).mp (Finset.mem_filter.mp hj).2
      have hu := hf.2.1 (e n j) hh
      dsimp [y]
      constructor <;> nlinarith
  have hcmp (j : ι) : ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (B-a n) (faceRoot (S j) (y n) (B-a n) (y n j)) (y n j) (N n) ≤
      faceLocal (S (k n)) (y n) (B-a n) ((N n:ℝ)*(U n-B)) (y n (k n)) (N n) := by
    filter_upwards [hfit,hord,hpos,hBA,hcover] with n hf ho hn ha hc
    exact faceSample_compare hn (x n) (e n) Y (k n) j ha
      (hf.1 (e n (k n))).1 ho hc hf.1 hf.2.1 hf.2.2
  exact faceLocal_competitive_winner S hN (sub_pos.mpr hAB)
    (tendsto_const_nhds.sub ha) hy (fun i j hj ↦ (Finset.mem_filter.mp hj).2)
    k j₀ huniq hb hfeas hcmp

end Asymptotics.Endpoint.Triang

end
