########################################################################
##
## Copyright (C) 2008-2026 The Octave Project Developers
##
## See the file COPYRIGHT.md in the top-level directory of this
## distribution or <https://octave.org/copyright/>.
##
## This file is part of Octave.
##
## Octave is free software: you can redistribute it and/or modify it
## under the terms of the GNU General Public License as published by
## the Free Software Foundation, either version 3 of the License, or
## (at your option) any later version.
##
## Octave is distributed in the hope that it will be useful, but
## WITHOUT ANY WARRANTY; without even the implied warranty of
## MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
## GNU General Public License for more details.
##
## You should have received a copy of the GNU General Public License
## along with Octave; see the file COPYING.  If not, see
## <https://www.gnu.org/licenses/>.
##
########################################################################

## -*- texinfo -*-
## @deftypefn {} {@var{C} =} idivide (@var{A}, @var{B}, @var{op})
## Integer division with different rounding rules.
##
## The standard behavior of integer division such as @code{@var{A} ./ @var{B}}
## is to round the result to the nearest integer.  This is not always the
## desired behavior and @code{idivide} permits integer element-by-element
## division to be performed with different treatment for the fractional
## part of the division as determined by the @var{op} flag.  @var{op} is
## a string with one of the values:
##
## @table @asis
## @item @qcode{"fix"}
## Calculate @code{@var{A} ./ @var{B}} with the fractional part rounded
## towards zero.
##
## @item @qcode{"round"}
## Calculate @code{@var{A} ./ @var{B}} with the fractional part rounded
## towards the nearest integer.
##
## @item @qcode{"floor"}
## Calculate @code{@var{A} ./ @var{B}} with the fractional part rounded
## towards negative infinity.
##
## @item @qcode{"ceil"}
## Calculate @code{@var{A} ./ @var{B}} with the fractional part rounded
## towards positive infinity.
## @end table
##
## @noindent
## If @var{op} is not given it defaults to @qcode{"fix"}.
## An example demonstrating these rounding rules is
##
## @example
## @group
## idivide (int8 ([-3, 3]), int8 (4), "fix")
##   @xresult{}   0   0
## idivide (int8 ([-3, 3]), int8 (4), "round")
##   @xresult{}  -1   1
## idivide (int8 ([-3, 3]), int8 (4), "floor")
##   @xresult{}  -1   0
## idivide (int8 ([-3, 3]), int8 (4), "ceil")
##   @xresult{}   0   1
## @end group
## @end example
##
## @seealso{ceil, floor, fix, round, ldivide, rdivide}
## @end deftypefn

function C = idivide (A, B, op)

  if (nargin < 2)
    print_usage ();
  endif

  if (nargin == 2)
    op = "fix";
  else
    op = lower (op);
  endif

  if (! isinteger (A) && ! isinteger (B))
    error ("idivide: at least one input (A or B) must be an integer type");
  elseif (isinteger (A) && isinteger (B) && ! strcmp (class (A), class (B)))
    error ("idivide: integer type of A (%s) must match integer type of B (%s)",
           class (A), class (B));
  endif

  if (strcmp (op, "round"))
    C = A ./ B;
    return;
  elseif (! any (strcmp (op, {"fix", "floor", "ceil"})))
    error ('idivide: unrecognized rounding type "%s"', op);
  endif

  ## Convert a floating point input to the integer type of the other input
  ## if that does not change any value.
  is_exact = true;
  if (! isinteger (A))
    cls = class (B);
    A_int = cast (A, cls);
    is_exact = all (A_int(:) == A(:));
    if (is_exact)
      A = A_int;
    endif
  else
    cls = class (A);
    if (! isinteger (B))
      B_int = cast (B, cls);
      is_exact = all (B_int(:) == B(:));
      if (is_exact)
        B = B_int;
      endif
    endif
  endif

  if (! is_exact)
    ## Fractional or out-of-range floating point input.
    C = cast (feval (op, double (A) ./ double (B)), cls);
    return;
  endif

  ## Subtracting the remainder, which has the sign of A, makes the division
  ## exact and rounds towards zero.  Unlike a comparison of C .* B with A, this
  ## can not saturate.  For B == 0, the remainder is 0 and C saturates.
  ## Any integer is divisible by -1.  Use a divisor of 1 to calculate that
  ## remainder because intmin % -1 overflows in C++.
  D = B;
  D(D == -1) = 1;
  R = rem (A, D);
  C = (A - R) ./ B;
  if (strcmp (op, "floor"))
    C -= (R != 0 & ((A < 0) != (B < 0)));
  elseif (strcmp (op, "ceil"))
    C += (R != 0 & ((A < 0) == (B < 0)));
  endif

endfunction


%!shared a, af, b, bf
%! a = int8 (3);
%! af = 3;
%! b = int8 ([-4, 4]);
%! bf = [-4, 4];

%!assert (idivide (a, b), int8 ([0, 0]))
%!assert (idivide (a, b, "floor"), int8 ([-1, 0]))
%!assert (idivide (a, b, "ceil"), int8 ([0, 1]))
%!assert (idivide (a, b, "round"), int8 ([-1, 1]))

%!assert (idivide (af, b), int8 ([0, 0]))
%!assert (idivide (af, b, "floor"), int8 ([-1, 0]))
%!assert (idivide (af, b, "ceil"), int8 ([0, 1]))
%!assert (idivide (af, b, "round"), int8 ([-1, 1]))

%!assert (idivide (a, bf), int8 ([0, 0]))
%!assert (idivide (a, bf, "floor"), int8 ([-1, 0]))
%!assert (idivide (a, bf, "ceil"), int8 ([0, 1]))
%!assert (idivide (a, bf, "round"), int8 ([-1, 1]))

%!shared c, d
%! c = int64 (4e16);
%! d = int64 ([-2e8, 2e8]);

%!assert <*61319> (idivide (c, d + int64 (1)), d + int64 ([-1, -1]))
%!assert <*61319> (idivide (c, d + int64 (1), "floor"), d + int64 ([-2, -1]))
%!assert <*61319> (idivide (c, d + int64 (1), "ceil"), d + int64 ([-1, 0]))
%!assert <*61319> (idivide (c, d + int64 (1), "round"), d + int64 ([-1, -1]))

%!assert <*61319> (idivide (c + int64 (1), d), d)
%!assert <*61319> (idivide (c + int64 (1), d, "floor"), d + int64 ([-1, 0]))
%!assert <*61319> (idivide (c + int64 (1), d, "ceil"), d + int64 ([0, 1]))
%!assert <*61319> (idivide (c + int64 (1), d, "round"), d)

## Test negative dividends and all combinations of signs
%!test <*69002>
%! A = int8 ([-3, 3]);
%! assert (idivide (A, int8 (4)), int8 ([0, 0]));
%! assert (idivide (A, int8 (4), "fix"), int8 ([0, 0]));
%! assert (idivide (A, int8 (4), "round"), int8 ([-1, 1]));
%! assert (idivide (A, int8 (4), "floor"), int8 ([-1, 0]));
%! assert (idivide (A, int8 (4), "ceil"), int8 ([0, 1]));
%!assert <*69002> (idivide (int16 ([-7, -4, 7, 11]), int16 (10)),
%!                 int16 ([0, 0, 0, 1]))
%!test <*69044>
%! A = int8 ([36, -36, 36, -36]);
%! B = int8 ([5, 5, -5, -5]);
%! assert (idivide (A, B, "fix"), int8 ([7, -7, -7, 7]));
%! assert (idivide (A, B, "floor"), int8 ([7, -8, -8, 7]));
%! assert (idivide (A, B, "ceil"), int8 ([8, -7, -7, 8]));

## Test quotients whose product with the divisor exceeds the integer range
%!assert <*69044> (idivide (uint8 ([42, 84, 255]), uint8 ([5, 7, 16]), "floor"),
%!                 uint8 ([8, 12, 15]))
%!assert <*69044> (idivide (intmax ("uint64"), uint64 (16)),
%!                 bitshift (intmax ("uint64"), -4))
%!assert <*69044> (idivide (intmin ("int64"), int64 (10), "ceil"),
%!                 int64 (-922337203685477580))

## Test division of intmin by -1, which saturates
%!test <*69044>
%! for cls = {"int8", "int16", "int32", "int64"}
%!   for op = {"fix", "round", "floor", "ceil"}
%!     C = idivide (intmin (cls{1}), cast (-1, cls{1}), op{1});
%!     assert (C, intmax (cls{1}));
%!   endfor
%! endfor

## Test division by zero
%!test <*69044>
%! A = int8 ([-24, 0, 24]);
%! for op = {"fix", "round", "floor", "ceil"}
%!   assert (idivide (A, int8 (0), op{1}), int8 ([-128, 0, 127]));
%! endfor

## Test all 8-bit inputs, for which division in double precision is exact
%!test <*69044>
%! for cls = {"int8", "uint8"}
%!   x = double (intmin (cls{1})):double (intmax (cls{1}));
%!   A = cast (x.', cls{1});
%!   B = cast (x, cls{1});
%!   for op = {"fix", "round", "floor", "ceil"}
%!     C = cast (feval (op{1}, x.' ./ x), cls{1});
%!     assert (idivide (A, B, op{1}), C);
%!   endfor
%! endfor

## Test floating point inputs with a fractional part or out of integer range
%!assert <*69044> (idivide (int8 ([-6, 6]), 1.25), int8 ([-4, 4]))
%!assert <*69044> (idivide (int8 ([-6, 6]), 1.25, "floor"), int8 ([-5, 4]))
%!assert <*69044> (idivide (int8 ([-6, 6]), 1.25, "ceil"), int8 ([-4, 5]))
%!assert <*69044> (idivide (1000, int8 ([-9, 9])), int8 ([-111, 111]))

## Test input validation
%!error idivide (uint8 (1))
%!error idivide (uint8 (1), 2, 3)
%!error <at least one input> idivide (1, 2)
%!error <at least one input> idivide ({1}, 2)
%!error <A \(int8\) must match.* B \(uint8\)> idivide (int8 (1), uint8 (2))
%!error <unrecognized rounding type "foo"> idivide (int8 (1), 2, "foo")
