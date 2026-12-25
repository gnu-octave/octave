########################################################################
##
## Copyright (C) 2026 The Octave Project Developers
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
## @deftypefn {} {@var{B} =} standardizeMissing (@var{A}, @var{indicator})
## Replace the values in @var{indicator} by the standard missing value.
##
## @var{B} has the size and class of @var{A}, with every element of @var{A}
## that equals an element of @var{indicator} replaced by the standard missing
## value of its class: @code{NaN} for @code{double} and @code{single}, and the
## empty character vector @qcode{''} for a cell array of character vectors.
##
## @var{indicator} follows the rules of
## @code{ismissing (@var{A}, @var{indicator})}: any numeric or logical value
## for a @code{double} @var{A}; the same class or @code{double} for a
## @code{single}, integer, or logical @var{A}; a character row vector for a
## character array; a character row vector or a cell array of them for a cell
## array of character vectors.
##
## Integer, logical, and character arrays have no standard missing value, so
## @var{B} is identical to @var{A}, once @var{indicator} has been checked.
## Other classes of @var{A} are rejected.
##
## Examples:
##
## @example
## @group
## standardizeMissing ([1, -99, 3, -99], -99)
##   @result{} [1, NaN, 3, NaN]
## standardizeMissing (@{"a", "NA", "b"@}, "NA")
##   @result{} @{"a", "", "b"@}
## @end group
## @end example
##
## @seealso{ismissing, rmmissing, fillmissing}
## @end deftypefn

function B = standardizeMissing (A, indicator)

  if (nargin != 2)
    print_usage ();
  endif

  try
    tf = ismissing (A, indicator);
  catch err
    error (strrep (err.message, 'ismissing:', 'standardizeMissing:'));
  end_try_catch

  B = A;
  if (isfloat (A))
    B(tf) = NaN;
  elseif (iscellstr (A))
    B(tf) = {""};
  endif

endfunction


## Values from Matlab R2024a
%!assert (standardizeMissing (1, 1), NaN)
%!assert (standardizeMissing (1, 0), 1)
%!assert (standardizeMissing (eye (2), 1), [NaN, 0; 0, NaN])
%!assert (standardizeMissing ([1:3; 4:6], [2, 3, 4, 5]), ...
%!        [1, NaN, NaN; NaN, NaN, 6])
%!assert (standardizeMissing (cat (3, 1, 2, 3, 4), 3), cat (3, 1, 2, NaN, 4))
%!assert (standardizeMissing ([1, 2, 3], []), [1, 2, 3])
%!assert (standardizeMissing ([1, 2, 3; 4, 5, 6], [1, 9; 8, 5]), ...
%!        [NaN, 2, 3; 4, NaN, 6])
%!assert (standardizeMissing ([1, 2, 3], true), [NaN, 2, 3])
%!assert (standardizeMissing ([1, NaN, 3], NaN), [1, NaN, 3])
%!assert (standardizeMissing ([1+2i, 3], 3), [1+2i, NaN])
%!assert (standardizeMissing (sparse ([1, 0, 2]), 2), sparse ([1, 0, NaN]))

## Class of the result
%!assert (standardizeMissing (double (1), single (1)), NaN)
%!assert (standardizeMissing (single (1), single (1)), single (NaN))
%!assert (standardizeMissing (single (1), double (1)), single (NaN))
%!assert (standardizeMissing (double (1), int32 (1)), NaN)

## Classes without a standard missing value
%!assert (standardizeMissing ("foo", "a"), "foo")
%!assert (standardizeMissing ("foo", "f"), "foo")
%!assert (standardizeMissing ("foo", "oo"), "foo")
%!assert (standardizeMissing (["foo"; "bar"], "oar"), ["foo"; "bar"])
%!assert (standardizeMissing (true, true), true)
%!assert (standardizeMissing (true, 1), true)
%!assert (standardizeMissing (int32 (1), int32 (1)), int32 (1))
%!assert (standardizeMissing (int32 (1), 1), int32 (1))
%!assert (standardizeMissing (uint32 (1), 1), uint32 (1))

## Cell arrays of character vectors
%!assert (standardizeMissing ({"foo"}, "f"), {"foo"})
%!assert (standardizeMissing ({"foo"}, {"f"}), {"foo"})
%!assert (standardizeMissing ({"foo"}, "foo"), {""})
%!assert (standardizeMissing ({"foo"}, {"foo"}), {""})
%!assert (standardizeMissing ({"foo", "bar"}, "foo"), {"", "bar"})
%!assert (standardizeMissing ({"foo", "bar"}, {"foo", "a"}), {"", "bar"})
%!assert (standardizeMissing ({"foo"}, {"f", "oo"}), {"foo"})
%!assert (standardizeMissing ({"a", ""}, ""), {"a", ""})

## Test input validation
%!error <Invalid call> standardizeMissing ()
%!error <Invalid call> standardizeMissing (1)
%!error <standardizeMissing: indicators of class 'struct' are not supported>
%! standardizeMissing ([1, 2, 3], struct ("a", 1));
%!error <standardizeMissing: INDICATOR must be numeric or logical>
%! standardizeMissing ([1, 2, 3], {1});
%!error <standardizeMissing: INDICATOR must be numeric or logical>
%! standardizeMissing ([1, 2, 3], "a");
%!error <standardizeMissing: INDICATOR must be uint8 or double>
%! standardizeMissing (uint8 (1), single (1));
%!error <standardizeMissing: INDICATOR must be a character vector>
%! standardizeMissing ("foo", 1);
%!error <standardizeMissing: character INDICATOR must be a row vector>
%! standardizeMissing (["foo"; "bar"], ["o"; "a"; "r"]);
%!error <standardizeMissing: INDICATOR must be a character row vector or a cell array of character row vectors>
%! standardizeMissing ({"foo"}, 1);
%!error <standardizeMissing: character INDICATOR must be a row vector>
%! standardizeMissing ({"foo"}, ["a"; "b"]);
%!error <standardizeMissing: character INDICATOR must be a row vector>
%! standardizeMissing ({"foo"}, {"c", ["a"; "b"]});
%!error <standardizeMissing: indicators are not supported when A is of class 'cell'>
%! standardizeMissing ({"abc", 1}, 1);
%!error <standardizeMissing: indicators are not supported when A is of class 'struct'>
%! standardizeMissing (struct ("a", "b"), 1);
