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

#include <limits>

#include "dMatrix.h"
#include "CMatrix.h"
#include "dDiagMatrix.h"
#include "gsvd.h"

#include "defun.h"
#include "defun-int.h"
#include "error.h"
#include "errwarn.h"
#include "utils.h"
#include "ovl.h"
#include "ov.h"

OCTAVE_BEGIN_NAMESPACE(octave)

template <typename T>
static typename math::gsvd<T>::Type
gsvd_type (int nargout, int nargin)
{
  if (nargout == 0 || nargout == 1)
    return octave::math::gsvd<T>::Type::sigma_only;
  else if (nargin < 3)
    return octave::math::gsvd<T>::Type::std;
  else
    return octave::math::gsvd<T>::Type::economy;
}

// Named do_gsvd to avoid conflicts with the gsvd class itself.
template <typename T>
static octave_value_list
do_gsvd (const T& A, const T& B,
         const octave_idx_type nargout, const octave_idx_type nargin)
{
  math::gsvd<T> result (A, B, gsvd_type<T> (nargout, nargin));

  octave_value_list retval (nargout);
  if (nargout <= 1)
    {
      using real_matrix = typename T::real_matrix_type;
      using real_elt = typename real_matrix::element_type;

      const auto c = result.singular_values_A ();
      const auto s = result.singular_values_B ();
      real_matrix sigma (c.rows (), 1);
      for (octave_idx_type i = 0; i < c.rows (); i++)
        sigma.xelem (i) = (s.xelem (i) == 0
                          ? std::numeric_limits<real_elt>::infinity ()
                          : c.xelem (i) / s.xelem (i));
      retval(0) = sigma;
    }
  else
    {
      switch (nargout)
        {
        case 5:
          retval(4) = result.singular_values_B ();
          OCTAVE_FALLTHROUGH;

        case 4:
          retval(3) = result.singular_values_A ();
          OCTAVE_FALLTHROUGH;

        case 3:
          retval(2) = result.right_singular_matrix ();
        }

      retval(1) = result.left_singular_matrix_B ();
      retval(0) = result.left_singular_matrix_A ();
    }

  return retval;
}

DEFUN (gsvd, args, nargout,
       doc: /* -*- texinfo -*-
@deftypefn  {} {@var{S} =} gsvd (@var{A}, @var{B})
@deftypefnx {} {[@var{U}, @var{V}, @var{X}, @var{C}, @var{S}] =} gsvd (@var{A}, @var{B})
@deftypefnx {} {[@var{U}, @var{V}, @var{X}, @var{C}, @var{S}] =} gsvd (@var{A}, @var{B}, 0)
@deftypefnx {} {[@var{U}, @var{V}, @var{X}, @var{C}, @var{S}] =} gsvd (@var{A}, @var{B}, "econ")
Compute the generalized singular value decomposition of (@var{A}, @var{B}).

The generalized singular value decomposition is defined by the following
relations:
@tex
$$ A = U C X^\dagger $$
$$ B = V S X^\dagger $$
$$ C^\dagger C + S^\dagger S = eye (q) $$
@end tex
@ifnottex

@example
@group
A = U*C*X'
B = V*S*X'
C'*C + S'*S = eye (q)
@end group
@end example

@end ifnottex

@noindent
where @code{q = rank ([@var{A}; @var{B}])} is the number of columns of @var{X},
@var{C} and @var{S}.  In the usual case where the stacked matrix
@code{[@var{A}; @var{B}]} has full column rank, @code{q = columns (@var{A})} and
@var{X} is square; otherwise @var{X} is @code{columns (@var{A})}-by-@var{q} and
the common null space of @var{A} and @var{B} is omitted.

The function @code{gsvd} normally returns just the vector of generalized
singular values
@tex
$$ \sqrt{{{diag (C^\dagger C)} \over {diag (S^\dagger S)}}} $$
@end tex
@ifnottex
@code{sqrt (diag (C'*C) ./ diag (S'*S))}.
@end ifnottex
The generalized singular values are returned in nondecreasing order.  The
columns of @var{X}, @var{C}, and @var{S} follow the same ordering.  The nonzero
entries of @var{S} lie on its main diagonal.  Those of @var{C} lie on the
diagonal with offset @code{max (0, @var{q} - rows (@var{C}))}.

If asked for five return values, it also computes
@tex
$U$, $V$, $X$, and $C$.
@end tex
@ifnottex
U, V, X, and C.
@end ifnottex

If the optional third input is present (@code{gsvd (@var{A}, @var{B}, 0)} or
@code{gsvd (@var{A}, @var{B}, "econ")}), @code{gsvd} constructs the
"economy-sized" decomposition.  In economy form @var{U} has
@code{min (rows (@var{A}), columns (@var{A}))} columns and @var{C} has that
many rows; @var{V} has @code{min (rows (@var{B}), columns (@var{A}))} columns
and @var{S} has that many rows.  @var{X} remains
@code{columns (@var{A})}-by-@var{q}.

Programming Note: before computing the column-pivoted QR factorization of
@code{[@var{A}; @var{B}]}, @code{gsvd} scales the two blocks independently by
powers of two.  This improves relative accuracy when their magnitudes differ
greatly.  The diagonal of @code{R} determines the numerical rank of the scaled
stack, which can differ from @code{rank ([@var{A}; @var{B}])} in finite
precision.  The returned factors use the original scales.  An SVD-based
cosine-sine decomposition of @code{Q} uses a Van Loan split to resolve small
sines when the corresponding cosines are close to one.

Near @code{realmax}, rounding a small diagonal entry of @var{S} can cause a
finite generalized singular value to overflow to @code{Inf}.  Entries of @var{X}
close to @code{realmax} can also overflow when @code{gsvd} restores the original
scales.
@seealso{svd}
@end deftypefn */)
{
  int nargin = args.length ();

  if (nargin < 2 || nargin > 3)
    print_usage ();

  octave_value_list retval;

  if (nargin == 3)
    {
      bool economy_arg
        = ((args(2).is_scalar_type () && ! args(2).iscomplex ()
            && args(2).scalar_value () == 0)
           || (args(2).is_string () && args(2).string_value () == "econ"));

      if (! economy_arg)
        error ("gsvd: optional third argument must be 0 or \"econ\"");
    }

  octave_value argA = args(0);
  octave_value argB = args(1);

  if (argA.columns () != argB.columns ())
    error ("gsvd: A and B must have the same number of columns");

  if (argA.is_single_type () || argB.is_single_type ())
    {
      if (argA.isreal () && argB.isreal ())
        {
          FloatMatrix tmpA = argA.xfloat_matrix_value ("gsvd: A must be a real or complex matrix");
          FloatMatrix tmpB = argB.xfloat_matrix_value ("gsvd: B must be a real or complex matrix");

          if (tmpA.any_element_is_inf_or_nan ())
            error ("gsvd: A cannot have Inf or NaN values");
          if (tmpB.any_element_is_inf_or_nan ())
            error ("gsvd: B cannot have Inf or NaN values");

          retval = do_gsvd (tmpA, tmpB, nargout, nargin);
        }
      else if (argA.iscomplex () || argB.iscomplex ())
        {
          FloatComplexMatrix ctmpA =
            argA.xfloat_complex_matrix_value ("gsvd: A must be a real or complex matrix");
          FloatComplexMatrix ctmpB =
            argB.xfloat_complex_matrix_value ("gsvd: B must be a real or complex matrix");

          if (ctmpA.any_element_is_inf_or_nan ())
            error ("gsvd: A cannot have Inf or NaN values");
          if (ctmpB.any_element_is_inf_or_nan ())
            error ("gsvd: B cannot have Inf or NaN values");

          retval = do_gsvd (ctmpA, ctmpB, nargout, nargin);
        }
      else
        error ("gsvd: A and B must be real or complex matrices");
    }
  else
    {
      if (argA.isreal () && argB.isreal ())
        {
          Matrix tmpA = argA.xmatrix_value ("gsvd: A must be a real or complex matrix");
          Matrix tmpB = argB.xmatrix_value ("gsvd: B must be a real or complex matrix");

          if (tmpA.any_element_is_inf_or_nan ())
            error ("gsvd: A cannot have Inf or NaN values");
          if (tmpB.any_element_is_inf_or_nan ())
            error ("gsvd: B cannot have Inf or NaN values");

          retval = do_gsvd (tmpA, tmpB, nargout, nargin);
        }
      else if (argA.iscomplex () || argB.iscomplex ())
        {
          ComplexMatrix ctmpA = argA.xcomplex_matrix_value ("gsvd: A must be a real or complex matrix");
          ComplexMatrix ctmpB = argB.xcomplex_matrix_value ("gsvd: B must be a real or complex matrix");

          if (ctmpA.any_element_is_inf_or_nan ())
            error ("gsvd: A cannot have Inf or NaN values");
          if (ctmpB.any_element_is_inf_or_nan ())
            error ("gsvd: B cannot have Inf or NaN values");

          retval = do_gsvd (ctmpA, ctmpB, nargout, nargin);
        }
      else
        error ("gsvd: A and B must be real or complex matrices");
    }

  return retval;
}

/*

## Basic tests of decomposition
%!test <*60273>
%! A = reshape (1:15,5,3);
%! B = magic (3);
%! [U,V,X,C,S] = gsvd (A,B);
%! assert (size (U), [5, 5]);
%! assert (size (V), [3, 3]);
%! assert (size (X), [3, 3]);
%! assert (size (C), [5, 3]);
%! assert (C(4:5, :), zeros (2,3));
%! assert (size (S), [3, 3]);
%! assert (U*C*X', A, 4*eps (norm (A)));
%! assert (V*S*X', B, 50*eps);
%! S0 = gsvd (A, B);
%! assert (size (S0), [3, 1]);
%! S1 = sort (svd (A / B));
%! assert (S0, S1, 10*eps);

%!test <*60273>
%! A = reshape (1:15,3,5);
%! B = magic (5);
%! [U,V,X,C,S] = gsvd (A,B);
%! assert (size (U), [3, 3]);
%! assert (size (V), [5, 5]);
%! assert (size (X), [5, 5]);
%! assert (size (C), [3, 5]);
%! assert (C(:, 1:2), zeros (3, 2));
%! assert (diag (C, 2), [0; 0.0439; 0.7432], 1e-4);
%! assert (size (S), [5, 5]);
%! assert (U*C*X', A, 120*eps);  # less accurate in this orientation
%! assert (V*S*X', B, 150*eps);  # for some reason.
%! S0 = gsvd (A, B);
%! assert (size (S0), [5, 1]);
%! S0 = S0(3:end);
%! S1 = sort (svd (A / B));
%! assert (S0, S1, 20*eps);

## Matlab compatibility: the generalized singular values are returned in
## nondecreasing order, and the C and S diagonals match Matlab's gsvd
## reference output for this problem (the example from
## <https://www.mathworks.com/help/matlab/ref/gsvd.html>).
%!test <*60273>
%! A = reshape (1:15, 5, 3);
%! B = magic (3);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (diag (C).', [0, 0.3155, 0.9807], 1e-4);
%! assert (diag (S).', [1, 0.9489, 0.1957], 1e-4);
%! assert (issorted (diag (C) ./ diag (S)));   # sigma nondecreasing
%! assert (issorted (gsvd (A, B)));            # vector form likewise

## Structural zeros must occupy their prescribed positions even when
## roundoff in Q1*Z exceeds the numerical zero tolerance.
%!test <*48807>
%! A = [1 1];
%! B = [10 0];
%! for opt = {{}, {0}, {"econ"}}
%!   [U, V, X, C, S] = gsvd (A, B, opt{1}{:});
%!   assert (C, [0 1]);
%!   assert (S, [1 0]);
%!   assert (gsvd (A, B, opt{1}{:}), [0; Inf]);
%!   assert (U*C*X', A, 100*eps (norm (A)));
%!   assert (V*S*X', B, 100*eps (norm (B)));
%! endfor

## The one-output form must recognize the same zero sine as the factors.
%!test <*48807>
%! A = eye (2);
%! B = [1 2; 2 4];
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (gsvd (A, B), [0.2; Inf], 100*eps);
%! assert (gsvd (A, B), diag (C) ./ diag (S), 100*eps);

## Roundoff from QR must not turn an all-zero block into nonzero values.
%!test
%! A = zeros (2);
%! B = [1 2; 3 4];
%! assert (gsvd (A, B), [0; 0]);
%! assert (gsvd (B, A), [Inf; Inf]);

## A zero stack has no value columns.
## Economy U and V still have orthonormal columns.
%!test
%! [U, V, X, C, S] = gsvd (zeros (4, 2), zeros (3, 2), "econ");
%! assert (size (X), [2 0]);
%! assert (size (C), [2 0]);
%! assert (size (S), [2 0]);
%! assert (U'*U, eye (2));
%! assert (V'*V, eye (2));
%! assert (size (gsvd (zeros (4, 2), zeros (3, 2))), [0 1]);

## Bug #68434: combined column-rank deficient input, here wide -- the stacked
## matrix [A; B] (6x8) has rank 2 < 8 = columns (A).  A and B are each rank 1,
## so the decomposition keeps q = 2 value-columns and the reconstruction must
## hold from the correct basis vectors.
%!test <*68434>
%! A = [1:8; 1:8; 1:8; 1:8];   # 4x8, rank 1
%! B = [8:-1:1; 8:-1:1];       # 2x8, rank 1
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 4*eps (norm (A)));
%! assert (V*S*X', B, 6*eps (norm (B)));

## Bug #68434: the degenerate single-row case (m = p = 1).  [A; B] is 2x8 with
## rank 2, so q = 2; reconstruction must hold.
%!test <*68434>
%! A = [1:8];      # 1x8, rank 1
%! B = [8:-1:1];   # 1x8, rank 1
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 10*eps (norm (A)));
%! assert (V*S*X', B, 6*eps (norm (B)));

## The QR + SVD construction must preserve signs/phases when extracting
## nonnegative C and S values.  Without carrying the signs into U and V this
## simple rank-1 case failed all three defining identities.
%!test <*48807>
%! A = [1 2 3; 2 4 6; 3 6 9];
%! B = [4 8 12; 5 10 15];
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 20*eps (norm (A)));
%! assert (V*S*X', B, 20*eps (norm (B)));
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! s = gsvd (A, B);
%! assert (size (s), [columns(C), 1]);

## The one-output form returns q = rank ([A; B]) generalized singular values,
## and for this shared-null-space case they match those computed from the
## five-output decomposition.
%!test <*48807>
%! A = [1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 0];
%! B = [4 0 0; 0 2 0; 1 1 0];
%! A(:, 3) = 2*A(:, 1) + A(:, 2);
%! B(:, 3) = 2*B(:, 1) + B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! s = gsvd (A, B);
%! assert (size (s), [columns(C), 1]);
%! assert (s, sort (sqrt (diag (C'*C) ./ diag (S'*S))), 20*eps);

## a few tests for gsvd.m
%!shared A0, B0, old_state, restore_state
%! old_state = randn ("state");
%! restore_state = onCleanup (@() randn ("state", old_state));
%! randn ("state", 40);  # initialize generator to make behavior reproducible
%! A0 = randn (5, 3);
%! B0 = diag ([1 2 4]);

## A (5x3) and B (3x3) are full rank
%!test <*48807>
%! A = A0;
%! B = B0;
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 5x3 full rank, B: 3x3 rank deficient
%!test <*48807>
%! A = A0;
%! B = B0;
%! B(2, 2) = 0;
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 5x3 rank deficient, B: 3x3 full rank
%!test <*48807>
%! A = A0;
%! B = B0;
%! A(:, 3) = 2*A(:, 1) - A(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A and B are both rank deficient and share the null vector [2; -1; -1], so
## the stacked matrix [A; B] is column-rank deficient (rank 2 < 3).  The
## decomposition keeps q = 2 value-columns with C'*C + S'*S = eye (2)
## (bug #48807).
%!test <*48807>
%! A = A0;
%! B = B0;
%! A(:, 3) = 2*A(:, 1) - A(:, 2);
%! B(:, 3) = 2*B(:, 1) - B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 22*eps (norm (A)));
%! assert (V*S*X', B, 22*eps (norm (B)));

## A (now 3x5) and B (now 5x5) are full rank
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 3x5 full rank, B: 5x5 rank deficient
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]);
%! B(2, 2) = 0;
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 3x5 rank deficient, B: 5x5 full rank
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]);
%! A(3, :) = 2*A(1, :) - A(2, :);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A (3x5) and B (5x5) are both rank deficient and share the null vector
## [2; -1; 0; 0; -1], so [A; B] is column-rank deficient (rank 4 < 5).
## Exercises the QR + SVD construction (bug #48807).
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]);
%! A(:, 5) = 2*A(:, 1) - A(:, 2);
%! B(:, 5) = 2*B(:, 1) - B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 20*eps (norm (A)));
%! assert (V*S*X', B, 20*eps (norm (B)));

## A: 5x3 complex full rank, B: 3x3 complex full rank
%!test <*48807>
%! randn ("state", 12345);  # initialize generator to make behavior reproducible
%! A = A0 + j* randn (5, 3);
%! B = diag ([1 2 4]) + j* diag ([4 -2 -1]);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 5x3 complex full rank, B: 3x3 complex rank deficient
%!test <*48807>
%! randn ("state", 42);   # make the randn below reproducible
%! A = A0 + j* randn (5, 3);
%! B = diag ([1 2 4]) + j* diag ([4 -2 -1]);
%! B(2, 2) = 0;
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 6*eps (norm (A)));
%! assert (V*S*X', B, 8*eps (norm (B)));

## A: 5x3 complex rank deficient, B: 3x3 complex full rank
%!test <*48807>
%! randn ("state", 42);   # make the randn below reproducible
%! A = A0 + j* randn (5, 3);
%! B = diag ([1 2 4]) + j* diag ([4 -2 -1]);
%! A(:, 3) = 2*A(:, 1) - A(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 12*eps (norm (A)));
%! assert (V*S*X', B, 12*eps (norm (B)));

## A (5x3) and B (3x3) are both complex and rank deficient, sharing the null
## vector [2; -1; -1], so [A; B] is column-rank deficient (rank 2 < 3).
## Exercises the QR + SVD construction (bug #48807).
%!test <*48807>
%! randn ("state", 42);   # make the randn below reproducible
%! A = A0 + j* randn (5, 3);
%! B = diag ([1 2 4]) + j* diag ([4 -2 -1]);
%! A(:, 3) = 2*A(:, 1) - A(:, 2);
%! B(:, 3) = 2*B(:, 1) - B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 20*eps (norm (A)));
%! assert (V*S*X', B, 20*eps (norm (B)));

## A (now 3x5) complex and B (now 5x5) complex are full rank
## now, A is 3x5
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]) + j* diag ([-5 4 -3 2 -1]);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 3x5 complex full rank, B: 5x5 complex rank deficient
%!test <*48807>
%! A = A0.';
%! B = diag ([1 0 4 8 16]) + j* diag ([-5 0 -3 2 -1]);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A: 3x5 complex rank deficient, B: 5x5 complex full rank
%!test <*48807>
%! A = A0.';
%! B = diag ([1 2 4 8 16]) + j* diag ([-5 4 -3 2 -1]);
%! A(3, :) = 2*A(1, :) - A(2, :);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## A (3x5) and B (5x5) are both complex and rank deficient, sharing the null
## vector [2; -1; 0; 0; -1], so [A; B] is column-rank deficient (rank 4 < 5).
## Exercises the QR + SVD construction (bug #48807).
%!test <*48807>
%! randn ("state", 42);   # make the randn below reproducible
%! A = A0.' + j* randn (3, 5);
%! B = diag ([1 2 4 8 16]) + j* diag ([-5 4 -3 2 -1]);
%! A(:, 5) = 2*A(:, 1) - A(:, 2);
%! B(:, 5) = 2*B(:, 1) - B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 25*eps (norm (A)));
%! assert (V*S*X', B, 30*eps (norm (B)));

## Both-wide input: A (3x5) and B (3x5) each have fewer rows than columns, and
## share a null space so [A; B] is column-rank deficient (rank 2 < 5).  The
## decomposition has q = rank ([A; B]) = 2 value-columns, X is 5x2, and
## C'*C + S'*S = eye (2) (bug #48807).
%!test <*48807>
%! A = [1 2 0 0 0; 3 1 0 0 0; 2 4 0 0 0];   # 3x5
%! B = [4 0 0 0 0; 0 2 0 0 0; 1 1 0 0 0];   # 3x5
%! A(:, 4) = A(:, 1) + A(:, 2);  A(:, 5) = A(:, 1) - A(:, 2);
%! B(:, 4) = B(:, 1) + B(:, 2);  B(:, 5) = B(:, 1) - B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (size (X), [5, 2]);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 25*eps (norm (A)));
%! assert (V*S*X', B, 40*eps (norm (B)));
%! s = gsvd (A, B);
%! assert (size (s), [columns(C), 1]);

## Wide input: A (4x8) and B (2x8) together have fewer rows than columns
## (rows (A) + rows (B) = 6 < 8 = columns (A)), so [A; B] is necessarily
## column-rank deficient.  Here both are rank 1, so q = rank ([A; B]) = 2: the
## decomposition keeps only the rank-2 value-columns -- X is 8x2, C is 4x2,
## S is 2x2 -- with C'*C + S'*S = eye (2) (matching Matlab, bug #48807).  A
## square n-by-n X cannot satisfy the identity here because C'*C + S'*S would
## then have rank at most rows (A) + rows (B) < columns (A).
%!test <*48807>
%! A = [1:8; 1:8; 1:8; 1:8];   # 4x8, rank 1
%! B = [8:-1:1; 8:-1:1];       # 2x8, rank 1
%! [U, V, X, C, S] = gsvd (A, B);
%! q = rank ([A; B]);          # = 2
%! assert (size (X), [columns(A), q]);
%! assert (size (C), [rows(A), q]);
%! assert (size (S), [rows(B), q]);
%! assert (C'*C + S'*S, eye (q), 20*eps);
%! assert (U*C*X', A, 20*eps (norm (A)));
%! assert (V*S*X', B, 20*eps (norm (B)));
%! s = gsvd (A, B);
%! assert (size (s), [q, 1]);

## Test that single inputs produce single outputs
%!test
%! A = A0.';
%! B = diag ([1 2 4 8 16]) + j* diag ([-5 4 -3 2 -1]);
%! s = gsvd (single (eye (5)), B);
%! assert (class (s), "single");
%! [U, V, X, C, S] = gsvd (single (eye(5)), B);
%! assert (class (U), "single");
%! assert (class (V), "single");
%! assert (class (X), "single");
%! assert (class (C), "single");
%! assert (class (S), "single");
%!
%! s = gsvd (A, single (eye (5)));
%! assert (class (s), "single");
%! [U, V, X, C, S] = gsvd (A, single (eye (5)));
%! assert (class (U), "single");
%! assert (class (V), "single");
%! assert (class (X), "single");
%! assert (class (C), "single");
%! assert (class (S), "single");

## Single-precision combined column-rank deficient input exercises the single
## QR + SVD construction (bug #48807).  A and B share the null vector
## [2; 1; -1], so rank ([A; B]) = 2 < 3.
%!test <*48807>
%! A = single ([1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 0]);
%! B = single ([4 0 0; 0 2 0; 1 1 0]);
%! A(:, 3) = 2*A(:, 1) + A(:, 2);
%! B(:, 3) = 2*B(:, 1) + B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (class (C), "single");
%! assert (C'*C + S'*S, eye (columns (C), "single"), 30*eps ("single"));
%! assert (U*C*X', A, 50*eps (norm (A)));
%! assert (V*S*X', B, 50*eps (norm (B)));

%!test <*48807>
%! A = single ([1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 0]) ...
%!     + single (i) * single ([1 0 0; 2 1 0; 0 3 0; 1 1 0; 2 0 0]);
%! B = single ([4 0 0; 0 2 0; 1 1 0]) ...
%!     + single (i) * single ([1 1 0; 0 2 0; 3 0 0]);
%! A(:, 3) = 2*A(:, 1) + A(:, 2);
%! B(:, 3) = 2*B(:, 1) + B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (class (C), "single");
%! assert (C'*C + S'*S, eye (columns (C), "single"), 30*eps ("single"));
%! assert (U*C*X', A, 50*eps (norm (A)));
%! assert (V*S*X', B, 50*eps (norm (B)));

## Economy-sized decomposition gsvd (A, B, 0): U/C keep min (rows (A), n)
## rows/columns and V/S keep min (rows (B), n), n = columns (A); X is n-by-q,
## q = rank ([A; B]).

## Tall A (5x3) full rank: U (5x5 -> 5x3) and C (5x3 -> 3x3) are trimmed; B is
## square so V, S are unchanged.
%!test
%! A = A0;
%! B = B0;
%! [U, V, X, C, S] = gsvd (A, B, 0);
%! assert (size (U), [5, 3]);
%! assert (size (V), [3, 3]);
%! assert (size (X), [3, 3]);
%! assert (size (C), [3, 3]);
%! assert (size (S), [3, 3]);
%! assert (C'*C + S'*S, eye (columns (C)), 5*eps);
%! assert (U*C*X', A, 60*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));

## Tall B (5x3) full rank: V (5x5 -> 5x3) and S (5x3 -> 3x3) are trimmed; A is
## square so U, C are unchanged.
%!test
%! A = B0;
%! B = [1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 7];   # 5x3, full rank
%! [U, V, X, C, S] = gsvd (A, B, 0);
%! assert (size (U), [3, 3]);
%! assert (size (V), [5, 3]);
%! assert (size (X), [3, 3]);
%! assert (size (C), [3, 3]);
%! assert (size (S), [3, 3]);
%! assert (C'*C + S'*S, eye (columns (C)), 10*eps);
%! assert (U*C*X', A, 20*eps(norm(A)));
%! assert (V*S*X', B, 20*eps(norm(B)));

## Tall A (5x3) economy on the QR + SVD construction: A and B share a null
## vector so rank ([A; B]) = 2 < 3, hence q = 2 value-columns.  Economy keeps
## U at 5x3 and C at 3x2, with the extra C row zero (bug #48807).
%!test <*48807>
%! A = [1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 0];
%! B = [4 0 0; 0 2 0; 1 1 0];
%! A(:, 3) = 2*A(:, 1) + A(:, 2);
%! B(:, 3) = 2*B(:, 1) + B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B, 0);
%! assert (size (U), [5, 3]);
%! assert (size (V), [3, 3]);
%! assert (size (X), [3, 2]);
%! assert (size (C), [3, 2]);
%! assert (size (S), [3, 2]);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 50*eps (norm (A)));
%! assert (V*S*X', B, 50*eps (norm (B)));

## Tall B (5x3) economy on the QR + SVD construction.  rank ([A; B]) = 2 < 3,
## so q = 2; economy keeps V at 5x3 and S at 3x2 (bug #48807).
%!test <*48807>
%! A = [1 2 0; 3 1 0; 2 4 0];
%! B = [4 0 0; 0 2 0; 1 1 0; 2 3 0; 1 0 0];
%! A(:, 3) = 2*A(:, 1) + A(:, 2);
%! B(:, 3) = 2*B(:, 1) + B(:, 2);
%! [U, V, X, C, S] = gsvd (A, B, 0);
%! assert (size (U), [3, 3]);
%! assert (size (V), [5, 3]);
%! assert (size (X), [3, 2]);
%! assert (size (C), [3, 2]);
%! assert (size (S), [3, 2]);
%! assert (C'*C + S'*S, eye (columns (C)), 20*eps);
%! assert (U*C*X', A, 50*eps (norm (A)));
%! assert (V*S*X', B, 50*eps (norm (B)));

## Economy decomposition with complex tall A.
%!test
%! A = A0 + i*[1 0 -1; 2 1 0; 0 3 1; 1 1 2; 2 0 1];
%! B = diag ([1 2 4]) + i*diag ([4 -2 -1]);
%! [U, V, X, C, S] = gsvd (A, B, 0);
%! assert (size (U), [5, 3]);
%! assert (size (V), [3, 3]);
%! assert (size (C), [3, 3]);
%! assert (size (S), [3, 3]);
%! assert (C'*C + S'*S, eye (columns (C)), 10*eps);
%! assert (U*C*X', A, 20*eps (norm (A)));
%! assert (V*S*X', B, 20*eps (norm (B)));

## Economy decomposition preserves single precision.
%!test
%! A = single (A0);
%! B = single ([1 2 0; 3 1 0; 2 4 0; 5 1 0; 1 1 7]);   # 5x3, full rank
%! [U, V, X, C, S] = gsvd (single (B0), B, 0);
%! assert (class (C), "single");
%! assert (size (V), [5, 3]);
%! assert (size (S), [3, 3]);
%! assert (C'*C + S'*S, eye (columns (C), "single"), 10*eps ("single"));
%! assert (V*S*X', B, 80*eps (norm (B)));

## Common rescaling preserves rank even if squaring the QR diagonal
## would overflow or underflow.
%!test
%! for scale = {1e200, 1e-200, single(1e20), single(1e-25)}
%!   a = scale{1};
%!   one = ones (1, class (a));
%!   tol = 20*eps (one);
%!   assert (gsvd (a, a), one, tol);
%!   [U, V, X, C, S] = gsvd (a, a);
%!   assert (U*C*X'/a, one, tol);
%!   assert (V*S*X'/a, one, tol);
%! endfor

## Check large ratios with enough headroom for rounding in S and X.
%!test
%! for ty = {"single", "double"}
%!   a = realmax (ty{1}) / 8;
%!   tol = 20*eps (ty{1});
%!   for n = 1:2
%!     B = eye (n, ty{1});
%!     A = a * B;
%!     assert (gsvd (A, B), diag (A), -tol);
%!     [U, V, X, C, S] = gsvd (A, B);
%!     assert (U*C*(X'/a), B, tol);
%!     assert (V*S*X', B, tol);
%!   endfor
%! endfor

## A tiny sine can be representable even when its square underflows.
%!test
%! b = -1e-200;
%! [U, V, X, C, S] = gsvd (1, b);
%! assert (gsvd (1, b), 1/abs (b), -100*eps);
%! assert (V*S*X'/b, 1, 100*eps);
%! assert (abs (V), 1, 100*eps);

## Padding with zeros must not discard a resolved cosine or sine.
%!test
%! A = zeros (100000, 2, "single");
%! A(1:2, :) = diag ([1, 0.005]);
%! B = eye (2, "single");
%! tol = 100*eps ("single");
%! [U, V, X, C, S] = gsvd (A, B, "econ");
%! assert (norm (U*C*X' - A, "fro") < tol);
%! assert (C'*C + S'*S, B, tol);
%! assert (diag (C) ./ diag (S), single ([0.005; 1]), tol);
%! [U, V, X, C, S] = gsvd (B, A, 0);
%! assert (norm (V*S*X' - A, "fro") < tol);
%! assert (C'*C + S'*S, B, tol);

## Long dot products must not introduce an independent direction.
## Check real and complex single inputs and the precision of the outputs.
%!test
%! for val = {single(1), single(1+2i)}
%!   A = repmat (val{1}, 10000, 2);
%!   B = ones (1, 2, "single");
%!   [U, V, X, C, S] = gsvd (A, B, "econ");
%!   assert (size (X), [2, 1]);
%!   for M = {U, V, X, C, S, gsvd(A, B)}
%!     assert (class (M{1}), "single");
%!   endfor
%!   tol = 100*eps ("single");
%!   assert (double (U)' * double (U), eye (2), double (tol));
%!   assert (norm (U*C*X' - A, "fro") < tol*norm (A, "fro"));
%!   assert (V*S*X', B, tol);
%! endfor

## Equal column norms give a unit ratio, also for long single vectors.
%!test
%! A = ones (1000000, 1, "single");
%! assert (gsvd (A, single (1000)), single (1), 100*eps ("single"));

## Independent power-of-two scaling preserves the relative accuracy
## of a small block in both output forms.
%!test
%! n = 200;
%! A = single (1e-5) * eye (n);
%! B = eye (n, "single");
%! s = gsvd (A, B);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (class (C), "single");
%! tol = 20*eps ("single");
%! assert (s, single (1e-5) * ones (n, 1, "single"), -tol);
%! assert (s, diag (C) ./ diag (S), -tol);
%! assert (norm (U*C*X' - A) < tol * norm (A));
%! assert (V*S*X', B, 100*eps ("single"));
%! assert (C'*C + S'*S, eye (columns (C), "single"), 100*eps ("single"));

## Double-precision analog with even smaller (but resolvable) cosines.
%!test
%! n = 150;
%! A = 1e-10 * eye (n);
%! B = eye (n);
%! s = gsvd (A, B);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (s, 1e-10 * ones (n, 1), -20*eps);
%! assert (s, diag (C) ./ diag (S), -20*eps);
%! assert (norm (U*C*X' - A) < 20*eps * norm (A));
%! assert (C'*C + S'*S, eye (columns (C)), 100*eps);

## The two blocks differ by many orders of magnitude.  Test both
## orientations, including the scaling of X in the reconstruction.
%!test
%! A = diag ([1e-30, 1e-36]);
%! B = 1e10 * eye (2);
%! assert (gsvd (A, B), [1e-46; 1e-40], -50*eps);
%! assert (gsvd (B, A), [1e40; 1e46], -50*eps);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 50*eps (norm (A)));
%! assert (V*S*X', B, 50*eps (norm (B)));
%! assert (C'*C + S'*S, eye (2), 50*eps);

## A tiny rank-one block has two exact zero cosines.
%!test
%! A = 1e-22 * [1 2 3; 2 4 6; 3 6 9];
%! B = eye (3);
%! s = gsvd (A, B);
%! assert (s(1:2), zeros (2, 1));
%! assert (s(3), 14e-22, -50*eps);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 100*eps (norm (A)));

## A sine that rounds to zero in single precision leaves a free
## column in V.  Full V must still be an orthonormal basis.
%!test
%! A = zeros (3000, 2, "single");
%! A(1,1) = A(2,2) = 1e20;
%! B = zeros (3, 2, "single");
%! B(1,1) = 1e-19;
%! B(2,2) = 3e-26;
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (class (S), "single");
%! assert (S(2,2), single (0));
%! assert (V'*V, eye (3, "single"), 20*eps ("single"));

## Very large generalized singular values need the Van Loan split.  A one-sided
## SVD of Q1 resolves cosines near 1 only to quadratic accuracy in the tiny
## sines, which caps the largest values near 1/sqrt (eps) and contaminates the
## B reconstruction.
%!test <*48807>
%! n = 30;
%! a = logspace (-14, 0, n);
%! b = a(end:-1:1);
%! W = gallery ("orthog", n);
%! Qa = gallery ("orthog", n, 2);
%! Qb = gallery ("orthog", n, 3);
%! A = Qa * diag (a) * W';
%! B = Qb * diag (b) * W';
%! truth = sort ((a ./ b)');
%! s = gsvd (A, B);
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (s(end-3:end), truth(end-3:end), -0.1);
%! assert (U*C*X', A, 5000*eps (norm (A)));
%! assert (V*S*X', B, 5000*eps (norm (B)));
%! assert (C'*C + S'*S, eye (columns (C)), 100*eps);

## Tiny sine/cosine directions must not destroy U/V orthogonality.  Forming
## singular vectors by direct division by tiny C/S values amplifies roundoff in
## q1z/q2z; the QR cleanup keeps the factors orthonormal while preserving
## reconstruction to roundoff.
%!test <*48807>
%! n = 6;
%! Qa = gallery ("orthog", n);
%! Qb = gallery ("orthog", n, 2);
%! W = gallery ("orthog", n, 3);
%! a = ones (1, n);  a(1) = 1e-8;
%! b = ones (1, n);  b(2) = 1e-8;
%! A = Qa * diag (a) * W';
%! B = Qb * diag (b) * W';
%! [U, V, X, C, S] = gsvd (A, B);
%! assert (U*C*X', A, 100*eps (norm (A)));
%! assert (V*S*X', B, 100*eps (norm (B)));
%! assert (U'*U, eye (columns (U)), 100*eps);
%! assert (V'*V, eye (columns (V)), 100*eps);

## Test input validation
%!error <Invalid call> gsvd ()
%!error <Invalid call> gsvd (1)
%!error <Invalid call> gsvd (1,2,3,4)
%!assert (gsvd (1, 2, 0), 0.5, eps)   # economy flag, sigma-only (1-output) form
%!assert (gsvd (1, 2, "econ"), 0.5, eps)
%!error <optional third argument must be 0 or "econ"> gsvd (1, 2, 1)
%!error <optional third argument must be 0 or "econ"> gsvd (1, 2, "foo")
%!error <optional third argument must be 0 or "econ"> gsvd (1, 2, [0, 0])
%!error <A and B must have the same number of columns> gsvd (1,[1, 2])
## Test input validation for single (real and complex) inputs.
%!error <A cannot have Inf or NaN values> gsvd (Inf, single (2))
%!error <A cannot have Inf or NaN values> gsvd (NaN, single (2))
%!error <B cannot have Inf or NaN values> gsvd (single (1), Inf)
%!error <B cannot have Inf or NaN values> gsvd (single (1), NaN)
%!error <A must be a real or complex matrix> gsvd ({1}, single (2i))
%!error <B must be a real or complex matrix> gsvd (single (i), {2})
%!error <A cannot have Inf or NaN values> gsvd (Inf, single (2i))
%!error <A cannot have Inf or NaN values> gsvd (NaN, single (2i))
%!error <B cannot have Inf or NaN values> gsvd (single (i), Inf)
%!error <B cannot have Inf or NaN values> gsvd (single (i), NaN)
## Test input validation for single, but not real or complex, inputs.
%!error <A and B must be real or complex matrices> gsvd ({1}, single (2))
%!error <A and B must be real or complex matrices> gsvd (single (1), {2})
## Test input validation for double (real and complex) inputs.
%!error <A cannot have Inf or NaN values> gsvd (Inf, 2)
%!error <A cannot have Inf or NaN values> gsvd (NaN, 2)
%!error <B cannot have Inf or NaN values> gsvd (1, Inf)
%!error <B cannot have Inf or NaN values> gsvd (1, NaN)
%!error <A must be a real or complex matrix> gsvd ({1}, 2i)
%!error <B must be a real or complex matrix> gsvd (i, {2})
%!error <A cannot have Inf or NaN values> gsvd (Inf, 2i)
%!error <A cannot have Inf or NaN values> gsvd (NaN, 2i)
%!error <B cannot have Inf or NaN values> gsvd (i, Inf)
%!error <B cannot have Inf or NaN values> gsvd (i, NaN)
## Test input validation for double, but not real or complex, inputs.
%!error <A and B must be real or complex matrices> gsvd ({1}, double (2))
%!error <A and B must be real or complex matrices> gsvd (double (1), {2})
## Test input validation in liboctave/numeric/gsvd.cc
%!error <A and B cannot be empty matrices> gsvd (zeros (0,1), 1)
%!error <A and B cannot be empty matrices> gsvd (1, zeros (0,1))

*/

OCTAVE_END_NAMESPACE(octave)
