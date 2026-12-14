////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 1997-2026 The Octave Project Developers
//
// See the file COPYRIGHT.md in the top-level directory of this
// distribution or <https://octave.org/copyright/>.
//
// This file is part of Octave.
//
// Octave is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// Octave is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with Octave; see the file COPYING.  If not, see
// <https://www.gnu.org/licenses/>.
//
////////////////////////////////////////////////////////////////////////

#if defined (HAVE_CONFIG_H)
#  include "config.h"
#endif

#include <algorithm>
#include <cmath>
#include <limits>
#include <type_traits>

#include "CMatrix.h"
#include "PermMatrix.h"
#include "dDiagMatrix.h"
#include "dMatrix.h"
#include "dRowVector.h"
#include "f77-fcn.h"
#include "fCMatrix.h"
#include "fDiagMatrix.h"
#include "fMatrix.h"
#include "fRowVector.h"
#include "gsvd.h"
#include "oct-error.h"
#include "oct-locbuf.h"
#include "oct-norm.h"
#include "qr.h"
#include "qrp.h"
#include "svd.h"

OCTAVE_BEGIN_NAMESPACE(octave)
OCTAVE_BEGIN_NAMESPACE(math)

template <typename T>
T
gsvd<T>::left_singular_matrix_A () const
{
  if (m_type == gsvd::Type::sigma_only)
    (*current_liboctave_error_handler)
      ("gsvd: U not computed because type == gsvd::sigma_only");

  return m_left_smA;
}

template <typename T>
T
gsvd<T>::left_singular_matrix_B () const
{
  if (m_type == gsvd::Type::sigma_only)
    (*current_liboctave_error_handler)
      ("gsvd: V not computed because type == gsvd::sigma_only");

  return m_left_smB;
}

template <typename T>
T
gsvd<T>::right_singular_matrix () const
{
  if (m_type == gsvd::Type::sigma_only)
    (*current_liboctave_error_handler)
      ("gsvd: X not computed because type == gsvd::sigma_only");

  return m_right_sm;
}

// Scale a nonzero block by a power of two near its Frobenius norm.
// The norm can overflow even when all of the entries are finite.
template <typename R>
static int
block_exponent (R norm)
{
  if (norm == 0)
    return 0;

  return (std::isfinite (norm) ? std::ilogb (norm)
                               : std::numeric_limits<R>::max_exponent - 1);
}

// Sort in the precision of the given pair of vectors.
template <typename V>
static void
sort_pairs (F77_INT *perm, F77_INT r, const V& c, const V& s)
{
  using R = typename V::element_type;
  OCTAVE_LOCAL_BUFFER (R, key, r);
  for (F77_INT j = 0; j < r; j++)
    key[j] = (s.xelem (j) == 0 ? std::numeric_limits<R>::infinity ()
                               : c.xelem (j) / s.xelem (j));

  std::stable_sort (perm, perm + r,
                    [key] (F77_INT i, F77_INT j) { return key[i] < key[j]; });
}

// Place the sorted values on the specified diagonal of C or S and form the
// matching columns of U or V.  The offset depends only on the shape, so a
// numerical zero leaves a gap in the diagonal.
template <typename T, typename Out>
static void
form_left_factor (const T& block, const typename T::real_row_vector_type& norms,
                  const typename Out::real_row_vector_type& val,
                  const F77_INT *perm, F77_INT offset, Out& sm,
                  typename Out::real_matrix_type& sigma)
{
  using P = typename T::value_type;
  using out_elt = typename Out::value_type;

  F77_INT nr = to_f77_int (sm.rows ());
  F77_INT nc = to_f77_int (sm.columns ());
  F77_INT r = to_f77_int (sigma.columns ());

  OCTAVE_LOCAL_BUFFER (F77_INT, order, std::min (nc, r));
  F77_INT nactive = 0;
  for (F77_INT t = offset; t < std::min (r, offset + nc); t++)
    {
      // Test the value in output precision.  A smaller working value
      // may round to zero, leaving this column for basis completion.
      auto value = val.xelem (perm[t]);
      if (value > 0)
        {
          sigma.xelem (t - offset, t) = value;
          order[nactive++] = t;
        }
    }

  if (nactive == 0)
    {
      for (F77_INT i = 0; i < nc; i++)
        sm.xelem (i, i) = out_elt (1);
      return;
    }

  // Start with the largest columns.  Normalizing the tiny ones first would
  // amplify their roundoff and perturb well-determined directions.
  std::stable_sort (order, order + nactive,
                    [&norms, &perm] (F77_INT i, F77_INT j)
                    { return norms.xelem (perm[i]) > norms.xelem (perm[j]); });

  // Standard QR supplies a full orthogonal complement.  For a rectangular
  // economy factor, pad with zero columns to generate just the additional
  // Householder Q columns needed, without forming an nr-by-nr matrix.
  bool full = (nr == nc);
  T active (nr, full ? nactive : nc, P ());
  for (F77_INT j = 0; j < nactive; j++)
    for (F77_INT i = 0; i < nr; i++)
      active.xelem (i, j) = block.xelem (i, perm[order[j]]);

  qr<T> fact (active, full ? qr<T>::std : qr<T>::economy);
  const T q = fact.Q ();
  const T tri = fact.R ();

  // Transfer the phase of each R diagonal entry to Q so that the
  // corresponding entry of C or S can be real and nonnegative.
  for (F77_INT j = 0; j < nactive; j++)
    {
      P d = tri.xelem (j, j);
      auto mag = std::abs (d);
      P phase = (mag > 0 ? d / mag : P (1));
      F77_INT col = order[j] - offset;
      for (F77_INT i = 0; i < nr; i++)
        sm.xelem (i, col) = out_elt (q.xelem (i, j) * phase);
    }

  F77_INT next = nactive;
  for (F77_INT col = 0; col < nc && next < nc; col++)
    {
      if (col + offset < r && sigma.xelem (col, col + offset) != 0)
        continue;

      for (F77_INT i = 0; i < nr; i++)
        sm.xelem (i, col) = out_elt (q.xelem (i, next));

      next++;
    }
}

template <typename T>
gsvd<T>::gsvd (const T& a, const T& b, gsvd::Type gsvd_type)
{
  if (a.isempty () || b.isempty ())
    (*current_liboctave_error_handler)
      ("gsvd: A and B cannot be empty matrices");

  m_type = gsvd_type;

  // Long dot products in single-precision QR can lose enough accuracy to make
  // identical columns appear independent.  For highly rectangular stacks use
  // double working precision when the dimension-scaled cutoff exceeds
  // sqrt (eps).  The returned factors retain the input precision.
  if constexpr (std::is_same_v<real_elt, float>)
    {
      octave_idx_type rows = a.rows () + b.rows ();
      octave_idx_type dim = std::max (rows, a.cols ());
      if (dim > 2 * std::min (rows, a.cols ())
          && dim * std::sqrt (std::numeric_limits<float>::epsilon ()) > 1)
        {
          using work_type = std::conditional_t<std::is_same_v<T, FloatMatrix>,
                                               Matrix, ComplexMatrix>;
          init<work_type> (a, b);
          return;
        }
    }

  init<T> (a, b);
}

template <typename T>
template <typename W>
void
gsvd<T>::init (const T& a, const T& b)
{
  using work_elt = typename W::real_elt_type;

  F77_INT m = to_f77_int (a.rows ());
  F77_INT n = to_f77_int (a.cols ());
  F77_INT p = to_f77_int (b.rows ());
  F77_INT mp = to_f77_int (a.rows () + b.rows ());

  // Balance the blocks before QR.  Otherwise forming Q can introduce absolute
  // errors of order eps in the smaller block and destroy relative accuracy in
  // the corresponding cosines or sines.
  const auto anorm = xfrobnorm (a);
  const auto bnorm = xfrobnorm (b);
  const int ea = block_exponent (anorm);
  const int eb = block_exponent (bnorm);
  const work_elt alpha = std::ldexp (work_elt (1), ea);
  const work_elt beta = std::ldexp (work_elt (1), eb);

  // Put the smaller scaled block last to reduce cancellation on the diagonal
  // of Householder Q.  Comparing the scaled norms keeps the row order
  // invariant under power-of-two changes of input scale.
  const bool b_first = (anorm / alpha < bnorm / beta);
  const F77_INT a_start = (b_first ? p : 0);
  const F77_INT b_start = (b_first ? 0 : m);
  using work_value = typename W::value_type;
  W ab (mp, n);
  for (F77_INT j = 0; j < n; j++)
    {
      for (F77_INT i = 0; i < m; i++)
        ab.xelem (a_start + i, j) = work_value (a.xelem (i, j)) / alpha;
      for (F77_INT i = 0; i < p; i++)
        ab.xelem (b_start + i, j) = work_value (b.xelem (i, j)) / beta;
    }

  // AB(:, perm) = Q * R, where Q has k = min (m+p, n) columns.
  qrp<W> fact (ab, qr<W>::economy);
  ab = W ();
  const W q_fact = fact.Q ();
  const W r_fact = fact.R ();

  F77_INT k = to_f77_int (q_fact.columns ());

  // Allow for roundoff in the QR and for the precision of the input columns.
  // Use magnitudes directly to avoid squaring extreme scales.
  const work_elt eps = std::numeric_limits<work_elt>::epsilon ();
  const work_elt input_eps = std::numeric_limits<real_elt>::epsilon ();
  work_elt rank_tol = std::max (std::max (mp, n) * eps, k * input_eps)
                      * std::abs (r_fact.xelem (0, 0));
  F77_INT r = 0;
  while (r < k && std::abs (r_fact.xelem (r, r)) > rank_tol)
    r++;

  // Split the first r columns of Q and undo the row permutation.
  // The SVD Q1 = U*C*Z' gives the common right basis Z for the
  // 2-by-1 cosine-sine decomposition.
  // Because Q has orthonormal columns, ||Q1 z|| and ||Q2 z|| are complementary
  // (their squares sum to 1), giving the cosines and sines directly.
  W q1 (m, r), q2 (p, r);
  for (F77_INT j = 0; j < r; j++)
    {
      for (F77_INT i = 0; i < m; i++)
        q1.xelem (i, j) = q_fact.xelem (a_start + i, j);
      for (F77_INT i = 0; i < p; i++)
        q2.xelem (i, j) = q_fact.xelem (b_start + i, j);
    }

  // Explicitly forming Q can put roundoff in a zero block.
  // Such a block has no nonzero reference value for a relative tolerance.
  if (anorm == 0)
    q1.fill (P ());
  if (bnorm == 0)
    q2.fill (P ());

  W q1z, q2z, z;
  if (r > 0)
    {
      svd<W> fact_q1 (q1, (m >= r ? svd<W>::Type::economy
                                  : svd<W>::Type::std));
      z = fact_q1.right_singular_matrix ();
      q1z = q1 * z;
      q2z = q2 * z;

      // Van Loan's split (Numer. Math. 46, 1985).  Near c = 1 the gaps between
      // cosines are quadratic in the sines, so the right singular vectors of
      // Q1 can mix directions with very different small sines.  Re-diagonalize
      // Q2*Z on the leading c > s subspace and apply the same rotation to both
      // blocks and to the common right basis.
      const auto cosines = fact_q1.singular_values ();
      const work_elt split = std::sqrt (work_elt (0.5));
      F77_INT ksplit = 0;
      while (ksplit < std::min (m, r) && cosines.dgxelem (ksplit) > split)
        ksplit++;

      if (ksplit > 0)
        {
          W tk = q2z.extract (0, 0, p - 1, ksplit - 1);

          // W must be the full ksplit-by-ksplit right factor; the economy SVD
          // would truncate it when the block is wide (p < ksplit).
          svd<W> fact_tk (tk, (p >= ksplit ? svd<W>::Type::economy
                                           : svd<W>::Type::std));
          W wk = fact_tk.right_singular_matrix ();

          z.insert (z.extract (0, 0, r - 1, ksplit - 1) * wk, 0, 0);
          q1z.insert (q1z.extract (0, 0, m - 1, ksplit - 1) * wk, 0, 0);
          // tk * wk = V_k * diag (s) up to roundoff: freshly diagonalized
          // sine columns.
          q2z.insert (tk * wk, 0, 0);
        }
    }

  q1 = W ();
  q2 = W ();

  // xcolnorms uses scaled sums of squares and accumulates single-precision
  // inputs in double precision.  This also preserves tiny, nonzero sines.
  const auto cnorm = xcolnorms (q1z);
  const auto snorm = xcolnorms (q2z);
  OCTAVE_LOCAL_BUFFER (work_elt, scale, r);
  OCTAVE_LOCAL_BUFFER (F77_INT, perm, r);
  work_elt maxC = 0, maxS = 0;

  // Scaling changes all finite ratios by the same positive factor.
  // Determine the structural zeros before any ratios can underflow
  // or overflow during conversion to the output precision.
  for (F77_INT j = 0; j < r; j++)
    {
      maxC = std::max (maxC, cnorm.xelem (j));
      maxS = std::max (maxS, snorm.xelem (j));
      perm[j] = j;
    }

  sort_pairs (perm, r, cnorm, snorm);

  // A rank-r stack forces r-m leading zero cosines and r-p trailing zero sines
  // when the respective block has fewer than r rows.
  // Classify additional numerical zeros in the balanced problem.
  F77_INT offset = std::max (F77_INT (0), r - m);
  work_elt zero_tol_C = std::max (r * input_eps, m * eps) * maxC;
  work_elt zero_tol_S = std::max (r * input_eps, p * eps) * maxS;
  typename T::real_row_vector_type cval (r), sval (r);

  for (F77_INT t = 0; t < r; t++)
    {
      F77_INT j = perm[t];
      work_elt c = (t < offset || cnorm.xelem (j) <= zero_tol_C
                    ? 0 : cnorm.xelem (j));
      work_elt s = (t >= p || snorm.xelem (j) <= zero_tol_S
                    ? 0 : snorm.xelem (j));

      // Normalize (alpha*c, beta*s) and transfer its length to X.
      // Factor out a common power of two first, so subnormal block
      // scales cannot round away a component before normalization.
      int e = (c == 0 ? eb : s == 0 ? ea
               : std::max (ea + std::ilogb (c), eb + std::ilogb (s)));
      c = std::ldexp (c, ea - e);
      s = std::ldexp (s, eb - e);
      work_elt h = std::hypot (c, s);
      scale[j] = std::ldexp (h, e);
      cval.xelem (j) = c / h;
      sval.xelem (j) = s / h;
    }

  // Rounding nearly equal ratios can change their final order.  The stable
  // sort preserves the original order of ratios that overflow to Inf or
  // underflow to zero in output precision.
  sort_pairs (perm, r, cval, sval);

  if (m_type == gsvd<T>::Type::sigma_only)
    {
      m_sigmaA.resize (r, 1);
      m_sigmaB.resize (r, 1);
      for (F77_INT t = 0; t < r; t++)
        {
          m_sigmaA.xelem (t) = cval.xelem (perm[t]);
          m_sigmaB.xelem (t) = sval.xelem (perm[t]);
        }
      return;
    }

  // Scatter R_r' * Z from pivoted to original column order.  Keep the
  // permutation in integer indices even for single-precision inputs.
  m_right_sm = T (n, r);
  if (r > 0)
    {
      const auto pvec = fact.P ().col_perm_vec ();
      const W rr = r_fact.extract (0, 0, r - 1, n - 1);
      const W xperm = rr.hermitian () * z;
      for (F77_INT t = 0; t < r; t++)
        {
          F77_INT j = perm[t];
          for (F77_INT i = 0; i < n; i++)
            m_right_sm.xelem (pvec.xelem (i), t)
              = P (xperm.xelem (i, j) * scale[j]);
        }
    }

  bool economy = (m_type == gsvd<T>::Type::economy);
  F77_INT u_cols = (economy ? std::min (m, n) : m);
  F77_INT v_cols = (economy ? std::min (p, n) : p);
  m_left_smA = T (m, u_cols, P ());
  m_left_smB = T (p, v_cols, P ());
  m_sigmaA = real_matrix (u_cols, r, real_elt (0));
  m_sigmaB = real_matrix (v_cols, r, real_elt (0));

  form_left_factor (q1z, cnorm, cval, perm, offset, m_left_smA, m_sigmaA);
  form_left_factor (q2z, snorm, sval, perm, 0, m_left_smB, m_sigmaB);
}

// Instantiations needed in octave::math namespace.
template class gsvd<Matrix>;
template class gsvd<FloatMatrix>;
template class gsvd<ComplexMatrix>;
template class gsvd<FloatComplexMatrix>;

OCTAVE_END_NAMESPACE(math)
OCTAVE_END_NAMESPACE(octave)
