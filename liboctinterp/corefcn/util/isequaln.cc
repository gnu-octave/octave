////////////////////////////////////////////////////////////////////////
//
// Copyright (C) 2026 The Octave Project Developers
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

#include "defun.h"
#include "isequal.h"
#include "ovl.h"

OCTAVE_BEGIN_NAMESPACE(octave)

DEFUN (isequaln, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{tf} =} isequaln (@var{x1}, @var{x2}, @dots{})
Return true if all of @var{x1}, @var{x2}, @dots{} are equal, treating
corresponding @code{NaN} elements as equal.

The comparison follows the same rules as @code{isequal}, except for its
treatment of @code{NaN} values and its use of @code{isequaln} overloads.

The real and imaginary parts of complex values are compared separately.
For example, @code{complex (NaN, 1)} is equal to itself, but not to
@code{complex (1, NaN)} or @code{NaN}.
@seealso{isequal}
@end deftypefn */)
{
  return ovl (do_isequal (args, true));
}

OCTAVE_END_NAMESPACE(octave)

/*
## test for equality
%!assert (isequaln (1,1), true)
%!assert (isequaln (1,1,1), true)
%!assert (isequaln ({1,2,NaN,4}, {1,2,NaN,4}), true)
%!assert (isequaln ({1,2,NaN,4}, {1,2,NaN,4}, {1,2,NaN,4}), true)
%!assert (isequaln ([1,2,NaN,4], [1,2,NaN,4]), true)
%!assert (isequaln ([1,2,NaN,4], [1,2,NaN,4], [1,2,NaN,4]), true)

## test for inequality
%!assert (isequaln (1,2), false)
%!assert (isequaln (1,1,2), false)
%!assert (isequaln ([1,2,NaN,4], [1,NaN,3,4]), false)
%!assert (isequaln ([1,2,NaN,4], [1,2,NaN,4], [1,NaN,3,4]), false)
%!assert (isequaln ([1,2,NaN,4], [1,2,3,4]), false)
%!assert (isequaln ([1,2,NaN,4], [1,2,NaN,4], [1,2,3,4]), false)

## test for equality (struct and cell)
%!shared st
%! st = struct ("a",NaN,"b",2);
%!assert (isequaln (st, st), true)
%!assert (isequaln (st, st, st), true)
%!assert (isequaln ({st, NaN}, {st, NaN}), true)

%!test
%! z = complex (NaN, 1);
%! assert (isequaln ([1, z], [1, z]), true);

## The real and imaginary parts of complex values are compared separately.
%!assert <*68121> (isequaln (complex (NaN, 1), complex (NaN, 1)), true)
%!assert <*68121> (isequaln (complex (NaN, 1), complex (1, NaN)), false)
%!assert <*68121> (isequaln (complex (NaN, 1), complex (NaN, 2)), false)
%!assert <*68121> (isequaln (complex (1, NaN), complex (2, NaN)), false)
%!assert <*68121> (isequaln (complex (NaN, 1), complex (NaN, NaN)), false)
%!assert <*68121> (isequaln (complex (NaN, NaN), complex (NaN, NaN)), true)
%!assert <*68121> (isequaln (complex (NaN, 1), NaN), false)
%!assert <*68121> (isequaln (NaN, complex (NaN, 1)), false)
%!assert <*68121> (isequaln (complex (NaN, 0), NaN), true)
%!assert <*68121> (isequaln (NaN, complex (NaN, 0)), true)
%!assert <*68121> (isequaln (complex (0, NaN), NaN), false)
%!assert <*68121> (isequaln (complex (NaN, 0), 1), false)

%!shared a, b, c
%! a = [5, 0, complex(0, 2), complex(NaN, 1)];
%! b = [5, 0, complex(0, 2), complex(1, NaN)];
%! c = [5, 0, complex(0, 2), complex(NaN, 2)];
## Dense arrays.
%!assert <*68121> (isequaln (a, [a(1:3), a(4)]), true)
%!assert <*68121> (isequaln (a, b), false)
%!assert <*68121> (isequaln (a, c), false)
%!assert <*68121> (isequaln (a, a, c), false)
%!assert <*68121> (isequaln ([NaN, 1], complex ([NaN, 2], 0)), false)
%!assert <*68121> (isequaln ([NaN, 1], complex ([NaN, 1], [0, 2])), false)
%!assert <*68121> (isequaln (complex (real (a), 0), real (a)), true)
## Single arrays, and single with double.
%!assert <*68121> (isequaln (single (a), single (c)), false)
%!assert <*68121> (isequaln (single (a), a), true)
%!assert <*68121> (isequaln (single (a), b), false)
%!assert <*68121> (isequaln (a, single (c)), false)
## Integer with complex.
%!assert <*68121> (isequaln (int8 ([5, 0, 0, 1]), a), false)
## Sparse matrices, and sparse with dense.
%!assert <*68121> (isequaln (sparse (a), sparse (a)), true)
%!assert <*68121> (isequaln (sparse (a), sparse (b)), false)
%!assert <*68121> (isequaln (sparse (a), sparse (c)), false)
%!assert <*68121> (isequaln (sparse ([a(4), 1i]), sparse ([a(4), 2+1i])), false)
%!assert <*68121> (isequaln (sparse ([5, 0, a(4)]), sparse ([0, 5, a(4)])), false)
%!assert <*68121> (isequaln (sparse (complex (NaN, 1)), sparse (NaN)), false)
%!assert <*68121> (isequaln (sparse (NaN), sparse (complex (NaN, 1))), false)
%!assert <*68121> (isequaln (sparse (complex (NaN, 0)), sparse (NaN)), true)
%!assert <*68121> (isequaln (sparse (a), a), true)
%!assert <*68121> (isequaln (c, sparse (a)), false)
%!assert <*68121> (isequaln (sparse (a), single (a)), true)
%!assert <*68121> (isequaln (single (c), sparse (a)), false)
## Values inside a cell and a struct.
%!assert <*68121> (isequaln ({a}, {b}), false)
%!assert <*68121> (isequaln (struct ("f", a), struct ("f", c)), false)
%!shared

%!testif ; __have_feature__ ('ENABLE_64')
%! n = 2^20;
%! x = sparse ([1, n], [1, n], [NaN, 1], n, n);
%! y = sparse ([1, n], [1, n], [NaN, 2], n, n);
%! assert (isequaln (x, y), false);
%! y(n,n) = 1;
%! assert (isequaln (x, y), true);

%!assert <*69177> (! isequaln ([24, 0.82945], single ([24, 0.82945])))
%!test <*69177>
%! d = [NaN, 0.82945, Inf];
%! s = single (d);
%! assert (! isequaln (d, s));
%! assert (! isequaln (s, d));
%! assert (! isequaln (struct ("x", s), struct ("x", d)));
%! assert (! isequaln (sparse (d), s));
%! assert (isequaln (double (s), s));
%! assert (isequaln (s, sparse (double (s))));

## Java objects
%!testif HAVE_JAVA; usejava ("jvm")  <*62930>
%! int1 = javaObject ("java.lang.Integer", 1.0);
%! int2 = javaObject ("java.lang.Integer", 2.0);
%! assert (isequaln (int1, int1));
%! assert (isequaln ({int1}, {int1}));
%! assert (! isequaln (int1, int2));
%! assert (! isequaln ({int1}, {int2}));

## Magic integer literals use generic numeric conversion for isequaln too.
%!test <*68121>
%! assert (! isequaln (9223372036854775807,
%!                     int64 (9223372036854775807)));
%! assert (isequaln (9223372036854775807, 9223372036854775806));
%! assert (isequaln ({9223372036854775807}, {9223372036854775806}));

## Input validation
%!error <Invalid call> isequaln ()
%!error <Invalid call> isequaln (1)
*/
