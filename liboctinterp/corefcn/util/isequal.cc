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

#include <algorithm>
#include <ranges>
#include <string>

#include "defun.h"
#include "error.h"
#include "interpreter-private.h"
#include "isequal.h"
#include "ov.h"
#include "ovl.h"
#include "pt-eval.h"

OCTAVE_BEGIN_NAMESPACE(octave)

//! Test whether a value belongs to the heterogeneous numeric-like group.
//!
//! The group includes numeric, character, and logical values in real or
//! complex, dense or sparse form.  This mirrors the
//! @c (isreal(x) || iscomplex(x)) test in the original M-file implementation.
//!
//! @param x The value to classify.
//! @return True if @p x can compare across numeric-like classes.

static inline bool
is_numeric_ish (const octave_value& x)
{
  return x.isreal () || x.iscomplex ();
}

//! Test class compatibility across all comparison arguments.
//!
//! Values are compatible when their classes match, or when every value is in
//! the heterogeneous numeric-like group.
//!
//! @param args The values to classify.
//! @return True if the values may compare equal.

static bool
class_compatible (const octave_value_list& args)
{
  auto others = std::views::iota (octave_idx_type (1), args.length ());

  builtin_type_t btyp0 = args(0).builtin_type ();
  if (btyp0 != btyp_unknown)
    {
      auto same_builtin_type = [&args, btyp0] (octave_idx_type k)
        { return args(k).builtin_type () == btyp0; };

      if (std::ranges::all_of (others, same_builtin_type))
        return true;
    }
  else
    {
      const std::string cls0 = args(0).class_name ();
      auto same_class = [&args, &cls0] (octave_idx_type k)
        { return args(k).class_name () == cls0; };

      if (std::ranges::all_of (others, same_class))
        return true;
    }

  auto numeric_ish = [&args] (octave_idx_type k)
    { return is_numeric_ish (args(k)); };

  return (is_numeric_ish (args(0))
          && std::ranges::all_of (others, numeric_ish));
}

//! Test dimension equality across all comparison arguments.
//!
//! Compare the stored dimension vectors directly.
//!
//! @param args The values whose dimensions are compared.
//! @return True if all values have equal dimensions.

static bool
sizes_equal (const octave_value_list& args)
{
  const dim_vector& d0 = args(0).dims ();
  for (int i = 1; i < args.length (); i++)
    if (args(i).dims () != d0)
      return false;
  return true;
}

octave_value
do_isequal (const octave_value_list& args, bool nan_equal)
{
  int n = args.length ();
  if (n < 2)
    print_usage ();

  if (! class_compatible (args))
    return false;

  if (! sizes_equal (args))
    return false;

  // max_recursion_depth is an alias for max_stack_depth.
  int max_recursion_depth
    = __get_evaluator__ ().max_stack_depth (ovl (), 1).int_value ();

  // Compare all arguments together, so that containers pass every
  // corresponding element to overloaded methods of nested objects.  The
  // virtual isequal method selects the implementation for each value type.
  return args(0).isequal (args.slice (1, n - 1), nan_equal,
                          max_recursion_depth);
}

DEFUN (isequal, args, ,
       doc: /* -*- texinfo -*-
@deftypefn {} {@var{tf} =} isequal (@var{x1}, @var{x2}, @dots{})
Return true if all of @var{x1}, @var{x2}, @dots{} are equal.

Values of the same class are equal when they have the same dimensions and
equal contents.  Numeric, logical, and character values may also compare
equal across classes.  When comparing @code{single} and @code{double}
values, the stored values must agree in double precision.  Corresponding
@code{NaN} elements compare unequal.  Use @code{isequaln} to treat them as
equal.

For classdef objects without an overloaded @code{isequal} method, compare stored
instance properties.  If a property has a get method, the value that it returns
is compared.  Dependent, Abstract, and Constant properties are excluded.  When
all corresponding elements refer to the same handle object, its properties are
not compared.  If the comparison encounters the same sequence of handles again
while comparing their properties, it treats that reference as equal.
@seealso{isequaln}
@end deftypefn */)
{
  return ovl (do_isequal (args, false));
}

OCTAVE_END_NAMESPACE(octave)

/*
## test empty input
%!assert (isequal ([], []), true)
%!assert (isequal ([], 1), false)
%!assert (isequal ([], [], 1), false)
%!assert (isequal ([], 1, []), false)
%!assert (isequal (1, [], []), false)

## test size and shape
%!assert (isequal ([1,2,3,4], [1,2,3,4]), true)
%!assert (isequal ([1;2;3;4], [1;2;3;4]), true)
%!assert (isequal ([1,2,3,4], [1;2;3;4]), false)
%!assert (isequal ([1,2,3,4], [1,2;3,4]), false)
%!assert (isequal ([1,2,3,4], [1,3;2,4]), false)
%!assert (isequal ([1,2,3,4], [1,2,3,4], [1,2,3,4]), true)
%!assert (isequal ([1;2;3;4], [1;2;3;4], [1;2;3;4]), true)
%!assert (isequal ([1,2,3,4], [1,2,3,4], [1;2;3;4]), false)
%!assert (isequal ([1,2,3,4], [1,2,3,4], [1,2;3,4]), false)
%!assert (isequal ([1,2,3,4], [1,2,3,4], [1,3;2,4]), false)

## General tests
%!test
%! A = 1:8;
%! B = reshape (A, 2, 2, 2);
%! assert (isequal (A, B), false);
%! assert (isequal (A, A, B), false);
%!test
%! A = reshape (1:8, 2, 2, 2);
%! B = A;
%! assert (isequal (A, B), true);
%! assert (isequal (A, A, B), true);
%!test
%! A = reshape (1:8, 2, 4);
%! B = reshape (A, 2, 2, 2);
%! assert (isequal (A, B), false);
%! assert (isequal (A, A, B), false);

## test characters and strings
%!assert (isequal ('a', "a"), true)
%!assert (isequal ('a', 'a', "a"), true)
%!assert (isequal ("abab", ["a", "b", "a", "b"]), true)
%!assert (isequal ("abab", "abab", ["a", "b", "a", "b"]), true)
%!assert (isequal (["a","b","c","d"], ["a","b","c","d"]), true)
%!assert (isequal (["a","b","c","d"], ["a","b","c","d"], ["a","b","c","d"]),
%!        true)
%!assert (isequal (["test   ";"strings"], ["test   ";"strings"]), true)
%!assert (isequal (["test   ";"strings"], ["test   ";"strings"],
%!                 ["test   ";"strings"]), true)
%!assert (isequal (["a","b","c","d"], ["a";"b";"c";"d"]), false)
%!assert (isequal (["a","b","c","d"], ["a","b","c","d"], ["a";"b";"c";"d"]),
%!        false)

## test all numeric built-in primitives
%!assert (isequal (false, 0))
%!assert (isequal (char (0), 0))
%!assert (isequal (false, logical (0), char (0),
%!                 int8 (0), int16 (0), int32 (0), int64 (0),
%!                 uint8 (0), uint16 (0), uint32 (0), uint64 (0),
%!                 double (0), single (0),
%!                 double (complex (0,0)), single (complex (0,0)),
%!                 sparse (false), sparse (logical (0)),
%!                 sparse (double (0)), sparse (single (0)),
%!                 sparse (double (complex (0,0))),
%!                 sparse (single (complex (0,0)))),
%!        true)
%!assert (isequal (true, logical (1), char (1),
%!                 int8 (1), int16 (1), int32 (1), int64 (1),
%!                 uint8 (1), uint16 (1), uint32 (1), uint64 (1),
%!                 double (1), single (1),
%!                 double (complex (1,0)), single (complex (1,0)),
%!                 sparse (true), sparse (logical (1)),
%!                 sparse (double (1)), sparse (single (1)),
%!                 sparse (double (complex (1,0))),
%!                 sparse (single (complex (1,0)))),
%!        true)

## test structures
%!assert (isequal (struct ([]), struct ([])), true)
%!assert (isequal (struct ([]), struct ([]), struct ([])), true)
%!assert (isequal (struct ("a",1), struct ("a",1)), true)
%!assert (isequal (struct ("a",1), struct ("a",1), struct ("a",1)), true)
%!assert (isequal (struct ("a",1), struct ("a",2)), false)
%!assert (isequal (struct ("a",1), struct ("a",1), struct ("a",2)), false)
%!assert (isequal (struct ("a",1), struct ("a",1,"b",2)), false)
%!assert (isequal (struct ("a",1), struct ("a",1),struct ("a",1,"b",2)), false)
%!assert (isequal (struct ("a",1), struct ("b",1)), false)
%!assert (isequal (struct ("a",1), struct ("a",1), struct ("b",1)), false)
%!assert (isequal (struct ("a",1,"b",2), struct ("a",1,"b",2)), true)
%!assert (isequal (struct ("a",1,"b",2), struct ("a",1,"b",2),
%!                 struct ("a",1,"b",2)), true)
%!assert (isequal (struct ("a",1,"b",2), struct ("b",2,"a",1)), true)
%!assert (isequal (struct ("a",1,"b",2), struct ("a",1,"b",2),
%!                 struct ("b",2,"a",1)), true)
%!assert (isequal (struct ("a","abc","b",2), struct ("a","abc","b",2)), true)
%!assert (isequal (struct ("a","abc","b",2), struct ("a","abc","b",2),
%!                 struct ("a","abc","b",2)), true)

## recursive structure
%!test
%! x.a = "a1";
%! x.b.a = "ba1";
%! x.b.b = "bb1";
%! assert (isequal (x, x), true);
%! assert (isequal (x, x, x), true);
%! y = x;
%! y.b.b = "bb2";
%! assert (isequal (x, y), false);
%! assert (isequal (x, x, y), false);
%! y = x;
%! y.b = rmfield (y.b, "b");
%! y.b.b.a = "bba1";
%! assert (isequal (x, y), false);
%! assert (isequal (x, x, y), false);

## struct array
%!test
%! x(1).a = 'A';
%! x(2).a = magic (3);
%! assert (isequal (x, x), true);
%! assert (isequal (x, x, x), true);
%! y = x;
%! y(2).a = { magic(3) };
%! assert (isequal (x, y), false);
%! assert (isequal (x, x, y), false);

## test cellstr
%!assert (isequal (cell (1,1), cell (1,1)), true)
%!assert (isequal (cell (1,1), cell (1,2)), false)
%!assert (isequal ({"a","b";"c","d"}, {"a","b";"c","d"}), true)
%!assert (isequal ({"a","b";"c","d"}, {"a","b";"c","d"}, {"a","b";"c","d"}),
%!                 true)
%!assert (isequal ({"a","b","c","d"}, {"a";"b";"c";"d"}), false)
%!assert (isequal ({"a","b","c","d"}, {"a","b","c","d"}, {"a";"b";"c";"d"}),
%!        false)
%!assert (isequal (["a","b","c","d"], {"a","b","c","d"}), false)
%!assert (isequal (["a","b","c","d"], ["a","b","c","d"], {"a","b","c","d"}),
%!        false)
%!test
%! x = { ["ab"; "cd"] ; ["ef"; "gh"] };
%! assert (isequal (x, x), true);
%! assert (isequal (x, x, x), true);
%! y = x;
%! y(2) = ["ef"; "gH"];
%! assert (isequal (x, y), false);
%! assert (isequal (x, x, y), false);

## test cells
%!assert (isequal (cell (1,1), cell (1,1)), true)
%!assert (isequal (cell (1,1), cell (1,1), cell (1,1)), true)
%!assert (isequal (cell (1,1), cell (1,2)), false)
%!assert (isequal (cell (1,1), cell (1,1), cell (1,2)), false)
%!assert (isequal ({"a",1}, {"a",1}), true)
%!assert (isequal ({"a",1}, {"a",1}, {"a",1}), true)
%!assert (isequal ({"a",1}, {"a",2}), false)
%!assert (isequal ({"a",1}, {"a",1}, {"a",2}), false)
%!assert (isequal ({"a",1}, {"b",1}), false)
%!assert (isequal ({"a",1}, {"a",1}, {"b",1}), false)
%!assert (isequal ({"a",1,"b",2}, {"a",1,"b",2}), true)
%!assert (isequal ({"a",1,"b",2}, {"a",1,"b",2}, {"a",1,"b",2}), true)
%!assert (isequal ({"a",1,"b",2}, {"b",2,"a",1}), false)
%!assert (isequal ({"a",1,"b",2}, {"a",1,"b",2}, {"b",2,"a",1}), false)
%!assert (isequal ({"a","abc","b",2}, {"a","abc","b",2}), true)
%!assert (isequal ({"a","abc","b",2}, {"a","abc","b",2}, {"a","abc","b",2}),
%!                 true)

## recursive cell
%!test
%! x = cell (1,3);
%! x{1} = {[1], [1 2]};
%! x{2} = true;
%! x{3} = {{"hello"}, {"world"}};
%! assert (isequal (x, x));
%! y = x;
%! y{3}{1}{1} = "goodbye";
%! assert (isequal (x, y), false);

## test function_handle
%!test
%! fcn = @(x) x.^2;
%! assert (isequal (fcn, fcn), true);
%! assert (isequal (fcn, fcn, fcn), true);
%! assert (isequal (fcn, @(x) x.^2), false);
%! assert (isequal (fcn, fcn, @(x) x.^2), false);
%! assert (isequal (@(x) x.^2, fcn), false);
%! assert (isequal (@(x) x.^2, @(x) x.^2, fcn), false);

## test for sparse matrices
%!shared A, Z
%!  if (__have_feature__ ("ENABLE_64"))
%!    A = sprand (2^31, 1000, 2^(-31));
%!    Z = sparse (2^31, 1000);
%!  else
%!    A = sprand (2^16, 1000, 2^(-16));
%!    Z = sparse (2^16, 1000);
%!  endif
%!assert (isequal (sparse ([]), []), true)
%!assert (isequal (sparse ([]), sparse ([]), []), true)
%!assert (isequal ([], sparse ([])), true)
%!assert (isequal ([], [], sparse ([])), true)
%!assert (isequal (sparse (0,1), sparse (0,1)), true)
%!assert (isequal (sparse (0,1), sparse (0,1), sparse (0,1)), true)
%!assert (isequal (sparse (0,1), zeros (0,1)), true)
%!assert (isequal (sparse (0,1), sparse (0,1), zeros (0,1)), true)
%!assert (isequal (sparse (2,2), sparse (2,2)), true)
%!assert (isequal (sparse (2,2), sparse (2,2), sparse (2,2)), true)
%!assert (isequal (zeros (2,2), sparse (2,2)), true)
%!assert (isequal (zeros (2,2), zeros (2,2), sparse (2,2)), true)
%!assert (isequal (speye (1), eye (1)), true)
%!assert (isequal (speye (1), speye (1), eye (1)), true)
%!assert (isequal (eye (300), speye (300)), true)
%!assert (isequal (eye (300), eye (300), speye (300)), true)
%!assert (isequal (sparse (0,1), sparse (1,0)), false)
%!assert (isequal (sparse (0,1), sparse (0,1), sparse (1,0)), false)
%!assert (isequal (Z, Z), true)
%!assert (isequal (A, A), true)
%!assert (isequal (A, Z), false)
%!assert (isequal (Z, Z, Z), true)
%!assert (isequal (A, A, A), true)
%!assert (isequal (A, Z, A), false)

## test NaN
%!assert (isequal (NaN, NaN), false)
%!assert (isequal (NaN, NaN, NaN), false)
%!assert (isequal (NaN, Inf), false)
%!assert (isequal (NaN, Inf, Inf), false)
%!assert (isequal (NaN, 1.0), false)
%!assert (isequal (NaN, 1.0, 1.0), false)
%!assert (isequal ([1,2,NaN,4], [1,2,NaN,4]), false)
%!assert (isequal ([1,2,NaN,4], [1,2,NaN,4], [1,2,NaN,4]), false)
%!assert (isequal (struct ("a",NaN,"b",2), struct ("a",NaN,"b",2)), false)
%!assert (isequal (struct ("a",NaN,"b",2), struct ("a",NaN,"b",2),
%!                 struct ("a",NaN,"b",2)), false)

## Matlab compatibility
%!assert (isequal (sparse (1), sparse (1)), true)
%!assert (isequal (sparse (1), sparse (1), sparse (1)), true)

## Java objects
%!testif HAVE_JAVA; usejava ("jvm")  <*62930>
%! int1 = javaObject ("java.lang.Integer", 1.0);
%! int2 = javaObject ("java.lang.Integer", 2.0);
%! assert (isequal (int1, int1));
%! assert (! isequal (int1, 1.0));
%! assert (! isequal (int1, int2));

## test input validation
%!error <Invalid call> isequal ()
%!error <Invalid call> isequal (1)

## Native implementation regressions
%!shared
%!assert (isequal ({"a ", "b"}, {"a", "b "}), false)

%!test <*68121>
%! for convert = {@single, @int8, @uint8, @int16, @uint16, ...
%!                @int32, @uint32, @int64, @uint64}
%!   for a = {0, 1, [0, 1, 0, 2], [0; 1; 0; 2]}
%!     x = sparse (a{1});
%!     y = convert{1} (a{1});
%!     assert (isequal (x, y));
%!     assert (isequal (y, x));
%!     assert (isequaln (x, y));
%!     assert (isequaln (y, x));
%!     y(end) += 1;
%!     assert (! isequal (x, y));
%!     assert (! isequaln (x, y));
%!   endfor
%! endfor
%! x = sparse ([0, NaN, Inf]);
%! y = single ([0, NaN, Inf]);
%! assert (! isequal (x, y));
%! assert (! isequal (y, x));
%! assert (isequaln (x, y));
%! assert (isequaln (y, x));
%! x = sparse (double (2^63));
%! y = int64 (9223372036854775807);
%! assert (! isequal (x, y));
%! assert (! isequaln (x, y));

## Compare stored values without rounding the double to single precision.
%!assert <*69178> (! isequal (single ([35, 0.68036]), double ([35, 0.68036])))
%!test <*69178>
%! for a = {0.68036, [35, 0.68036], 2^24 + 1, 1 + eps, ...
%!          complex(1, 0.68036), complex([1, 2], [0.68036, 3])}
%!   d = a{1};
%!   s = single (d);
%!   exact = double (s);
%!   for f = {@isequal, @isequaln}
%!     assert (! f{1} (d, s));
%!     assert (! f{1} (s, d));
%!     assert (! f{1} (s, exact, d));
%!     assert (! f{1} ({s}, {d}));
%!     assert (! f{1} (sparse (d), s));
%!     assert (! f{1} (s, sparse (d)));
%!     assert (f{1} (s, exact));
%!     assert (f{1} (exact, s));
%!     assert (f{1} (sparse (exact), s));
%!   endfor
%! endfor

## A small nonzero double differs from single zero, even in sparse storage.
%!test <*69178>
%! t = 1e-60;
%! for a = {t, -t, complex(t, -t), [t, 1, 0], [0; -t; 1], ...
%!          [1, t; -t, 2], complex([0, 1], [t, 2])}
%!   x = sparse (a{1});
%!   y = single (a{1});
%!   for f = {@isequal, @isequaln}
%!     assert (! f{1} (a{1}, y));
%!     assert (! f{1} (x, y));
%!     assert (! f{1} (y, x));
%!     assert (! f{1} ({x}, {y}));
%!   endfor
%! endfor
%! x = sparse ([t, NaN, 1]);
%! y = single ([0, NaN, 1]);
%! assert (! isequal (x, y));
%! assert (! isequaln (x, y));
%! assert (! isequaln (y, x));
%! assert (! isequal (sparse (t), int64 (0)));
%! assert (! isequaln (sparse (2^-149), single (0)));
%! assert (! isequal (single ([1, 0]), sparse ([t, 1])));

## Exercise shared and separate storage in the dense comparison paths.
%!test <*68121>
%! for convert = {@double, @single, @int8, @uint8, @int16, @uint16, ...
%!                @int32, @uint32, @int64, @uint64, @logical, @char}
%!   a = convert{1} ([0, 1, 0, 1]);
%!   b = a;
%!   b(1) = 1;
%!   b(1) = 0;
%!   assert (isequal (a, a));
%!   assert (isequal (a, b));
%!   assert (isequaln (a, b));
%!   b(4) = 0;
%!   assert (! isequal (a, b));
%!   assert (! isequaln (a, b));
%! endfor

%!test <*68121>
%! for convert = {@double, @single}
%!   a = convert{1} ([0, -0, Inf, -Inf]);
%!   b = convert{1} ([-0, 0, Inf, -Inf]);
%!   assert (isequal (a, b));
%!   assert (isequaln (a, b));
%!   real_nan = convert{1} ([NaN, NA]);
%!   complex_nan = complex (convert{1} ([NaN, 1]), convert{1} ([1, NaN]));
%!   for z = {real_nan, complex_nan}
%!     a = z{1};
%!     b = a;
%!     b(1) = 0;
%!     b(1) = a(1);
%!     assert (! isequal (a, a));
%!     assert (! isequal (a, b));
%!     assert (isequaln (a, a));
%!     assert (isequaln (a, b));
%!   endfor
%! endfor

%!test
%! z = complex (NaN, 1);
%! assert (isequal ([1, z], [1, z]), false);
%! assert (isequaln ([1, z], [1, z]), true);

%!test
%! x.a = 1;
%! y.a = {1};
%! assert (isequal (x, y), false);
%! x.a = [];
%! y.a = cell (0, 0);
%! assert (isequal (x, y), false);

%!test <*68121>
%! x = containers.Map ();
%! y = containers.Map ();
%! x("self") = x;
%! y("self") = y;
%! max_recursion_depth (32, "local");
%! assert (isequal (x, x));
%! assert (isequaln (x, x));
%! assert (isequal (x, y));
%! assert (isequaln (x, y));
%! x("value") = 1;
%! y("value") = 2;
%! assert (! isequal (x, y));
%! assert (! isequaln (x, y));

%!test <*68121>
%! x = 1;
%! for k = 1:40
%!   x = {x};
%! endfor
%! max_stack_depth (32, "local");
%! fail ("isequal (x, x)", "max_stack_depth exceeded");
%! fail ("isequaln (x, x)", "max_stack_depth exceeded");
%! max_recursion_depth (64, "local");
%! assert (isequal (x, x));
%! assert (isequaln (x, x));

## Magic integer literals have class double and must use the generic numeric
## conversion path instead of raw int64 or uint64 payload comparison.
%!test <*68121>
%! imax = int64 (9223372036854775807);
%! umax = uint64 (18446744073709551615);
%! assert (! isequal (9223372036854775807, imax));
%! assert (! isequal (imax, 9223372036854775807));
%! assert (! isequal (18446744073709551615, umax));
%! assert (! isequal (umax, 18446744073709551615));
%! assert (isequal (9223372036854775807, 9223372036854775806));
%! assert (isequal (9223372036854775806, 9223372036854775807));
%! assert (isequal ({9223372036854775807}, {9223372036854775806}));
%! assert (isequal ({9223372036854775806}, {9223372036854775807}));
*/
