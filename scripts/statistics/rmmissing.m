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
## @deftypefn  {} {@var{R} =} rmmissing (@var{A})
## @deftypefnx {} {@var{R} =} rmmissing (@var{A}, @var{dim})
## @deftypefnx {} {@var{R} =} rmmissing (@dots{}, @var{name}, @var{value})
## @deftypefnx {} {[@var{R}, @var{tf}] =} rmmissing (@dots{})
## Remove the rows or columns of @var{A} that contain missing values.
##
## @var{A} is a vector or a matrix.  Its missing values are those that
## @code{ismissing} marks: @code{NaN} for floating point types and the empty
## character vector @qcode{''} for a cell array of character vectors.  Other
## classes have no missing values, so @var{R} is identical to @var{A}.
##
## With @var{dim} equal to 1, @code{rmmissing} removes the rows that contain
## a missing value; with 2, the columns.  The default is the first non-singleton
## dimension so the missing elements of a vector are removed one by one, and for
## a matrix it is missing rows.
##
## The following @var{name}, @var{value} pairs are accepted:
##
## @table @asis
## @item @qcode{"MinNumMissing"}
## A non-negative integer: a row or column is removed only if it contains at
## least this many missing values (default 1).  With 0, every row or column
## is removed.
##
## @item @qcode{"MissingLocations"}
## A logical array with the same size as @var{A} that marks its missing values,
## in place of those that @code{ismissing} finds.
## @end table
##
## The optional output @var{tf} is a logical vector with one element per row
## (@var{dim} = 1) or column (@var{dim} = 2) of @var{A}, true where it was
## removed.
##
## @seealso{ismissing, standardizeMissing, fillmissing}
## @end deftypefn

function [R, tf] = rmmissing (A, varargin)

  if (nargin < 1)
    print_usage ();
  endif

  if (ndims (A) > 2)
    error ("rmmissing: A must be a vector or a matrix");
  endif

  dim = [];
  minnum = 1;
  locs = [];

  args = varargin;
  if (! isempty (args) && ! ischar (args{1}))
    dim = args{1};
    if (! (isscalar (dim) && (isnumeric (dim) || islogical (dim))
           && (dim == 1 || dim == 2)))
      error ("rmmissing: DIM must be 1 or 2");
    endif
    args(1) = [];
  endif

  if (mod (numel (args), 2) != 0)
    error ("rmmissing: optional arguments must be NAME, VALUE pairs");
  endif

  for i = 1:2:numel (args)
    name = args{i};
    value = args{i+1};
    if (! (ischar (name) && isrow (name)))
      error ("rmmissing: parameter NAME must be a character vector");
    endif
    switch (lower (name))

      case "minnummissing"
        if (! (isscalar (value) && (isreal (value) && ! ischar (value))
               && value >= 0 && fix (value) == value))
          error ("rmmissing: 'MinNumMissing' must be a non-negative integer");
        endif
        minnum = value;

      case "missinglocations"
        if (! (islogical (value) && size_equal (value, A)))
          error ("rmmissing: 'MissingLocations' must be a logical array of the same size as A");
        endif
        locs = value;

      otherwise
        error ("rmmissing: unknown parameter '%s'", name);

    endswitch
  endfor

  if (isempty (dim))
    ## Find the first non-singleton dimension.
    (dim = find (size (A) != 1, 1)) || (dim = 1);
  endif

  if (isempty (locs))
    locs = ismissing (A);
  endif

  if (dim == 1)
    tf = sum (locs, 2) >= minnum;
    R = A(! tf, :);
  else
    tf = sum (locs, 1) >= minnum;
    R = A(:, ! tf);
  endif

endfunction


## Values from Matlab R2024a
%!assert (rmmissing ([1, NaN, 3]), [1, 3])
%!assert (rmmissing ([1; NaN; 3]), [1; 3])
%!assert (rmmissing ("abcd f"), "abcd f")
%!assert (rmmissing ({"xxx", "", "xyz"}), {"xxx", "xyz"})
%!assert (rmmissing ({"xxx", ""; "xyz", "yyy"}), {"xyz", "yyy"})
%!assert (rmmissing ({"xxx", ""; "xyz", "yyy"}, 2), {"xxx"; "xyz"})
%!assert (rmmissing ([1, 2; NaN, 2]), [1, 2])
%!assert (rmmissing ([1, 2; NaN, 2], 2), [2; 2])
%!assert (rmmissing ([1, NaN, 3], 1), zeros (0, 3))
%!assert (rmmissing ([1; NaN; 3], 2), zeros (3, 0))
%!assert (rmmissing ([1, 2; NaN, 4; NaN, NaN], "MinNumMissing", 2), ...
%!        [1, 2; NaN, 4])
%!assert (rmmissing ([1, NaN, 3], "MinNumMissing", 0), zeros (1, 0))
%!assert (rmmissing ([1, NaN, 3], "MinNumMissing", 2), [1, NaN, 3])
%!assert (rmmissing ([1, NaN; 3, 4], "MinNumMissing", 0), zeros (0, 2))
%!assert (rmmissing ([1, NaN; 3, 4], 2, "MinNumMissing", 0), zeros (2, 0))
%!assert (rmmissing ([1, 2; 3, 4], "MinNumMissing", true), [1, 2; 3, 4])
%!assert (rmmissing ([1, 2, 3], "minnummissing", 1), [1, 2, 3])
%!assert (rmmissing (single ([1, 2, NaN; 3, 4, 5])), single ([3, 4, 5]))

## Second output
%!test
%! x = [1, NaN, 3, NaN, 5, 6];
%! [~, tf] = rmmissing (x);
%! assert (tf, logical ([0, 1, 0, 1, 0, 0]));
%! x = reshape (x, [2, 3]);
%! [~, tf] = rmmissing (x);
%! assert (tf, logical ([0; 1]));
%! [~, tf] = rmmissing (x, 2);
%! assert (tf, logical ([1, 1, 0]));
%! [~, tf] = rmmissing (x, 1, "MinNumMissing", 2);
%! assert (tf, logical ([0; 1]));
%! [~, tf] = rmmissing (x, 2, "MinNumMissing", 2);
%! assert (tf, logical ([0, 0, 0]));

## Classes without missing values
%!assert (rmmissing (true (3)), true (3))
%!assert (rmmissing (int32 (ones (3))), int32 (ones (3)))
%!assert (rmmissing ({1, 2, 3}), {1, 2, 3})
%!assert (rmmissing ([struct("a", 1), struct("a", 2)]), ...
%!        [struct("a", 1), struct("a", 2)])

## Empty input
%!assert (rmmissing ([]), [])
%!assert (rmmissing (ones (1, 0)), ones (1, 0))
%!assert (rmmissing (ones (1, 0), 1), ones (1, 0))
%!assert (rmmissing (ones (1, 0), 2), ones (1, 0))
%!assert (rmmissing (ones (0, 1)), ones (0, 1))
%!assert (rmmissing (ones (0, 1), 1), ones (0, 1))
%!assert (rmmissing (ones (0, 1), 2), ones (0, 1))
%!test
%! [R, tf] = rmmissing ([]);
%! assert (R, []);
%! assert (tf, false (0, 1));
%!test
%! [R, tf] = rmmissing (zeros (0, 3));
%! assert (R, zeros (0, 3));
%! assert (tf, false (0, 1));
%!test
%! [R, tf] = rmmissing (zeros (0, 3), 2);
%! assert (R, zeros (0, 3));
%! assert (tf, false (1, 3));
%!test
%! [R, tf] = rmmissing (zeros (3, 0));
%! assert (R, zeros (3, 0));
%! assert (tf, false (3, 1));
%!test
%! [R, tf] = rmmissing (zeros (1, 0));
%! assert (R, zeros (1, 0));
%! assert (tf, false (1, 0));
%!test
%! [R, tf] = rmmissing (cell (0, 2));
%! assert (R, cell (0, 2));
%! assert (tf, false (0, 1));

## MissingLocations, values from Matlab R2026b
%!assert (rmmissing ([1, 2; 3, 4], "MissingLocations", logical ([0, 1; 0, 0])),
%!        [3, 4])
%!assert (rmmissing (int8 ([1, 2, 3]), "MissingLocations", logical ([0, 1, 0])),
%!        int8 ([1, 3]))
%!assert (rmmissing ([1, NaN, 3], "MissingLocations", logical ([1, 0, 0])),
%!        [NaN, 3])
%!assert (rmmissing ("abc", "MissingLocations", logical ([0, 1, 0])), "ac")
%!assert (rmmissing ([1, 2; 3, 4], 2, ...
%!                   "MissingLocations", logical ([0, 1; 0, 1]), ...
%!                   "MinNumMissing", 2), [1; 3])

## Test input validation
%!error <Invalid call> rmmissing ()
%!error <rmmissing: A must be a vector or a matrix> rmmissing (ones (2, 2, 2))
%!error <rmmissing: A must be a vector or a matrix> rmmissing (ones (0, 1, 2))
%!error <rmmissing: DIM must be 1 or 2> rmmissing ([1, 2], [1, 2])
%!error <rmmissing: DIM must be 1 or 2> rmmissing ([1, 2], {1})
%!error <rmmissing: DIM must be 1 or 2> rmmissing ([1, 2; 3, 4], 5)
%!error <rmmissing: DIM must be 1 or 2> rmmissing ([1, 2, 3], 0)
%!error <rmmissing: DIM must be 1 or 2> rmmissing ([], 5)
%!error <rmmissing: optional arguments must be NAME, VALUE pairs>
%! rmmissing ([1, 2, 3], "MinNumMissing");
%!error <rmmissing: parameter NAME must be a character vector>
%! rmmissing ([1, 2, 3], 1, 2, 3);
%!error <rmmissing: parameter NAME must be a character vector>
%! rmmissing ([1, 2, 3], ["MinNumMissing   "; "MissingLocations"], 1);
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([1, 2; 3, 4], "MinNumMissing", [1, 2, 3]);
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([1, 2; 3, 4], "MinNumMissing", {1});
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([1, 2; 3, 4], "MinNumMissing", "1");
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([1, 2; 3, 4], 2, "MinNumMissing", -2);
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([], "MinNumMissing", -2);
%!error <rmmissing: 'MinNumMissing' must be a non-negative integer>
%! rmmissing ([1, 2; 3, 4], "MinNumMissing", 3.8);
%!error <rmmissing: 'MissingLocations' must be a logical array of the same size as A>
%! rmmissing ([1, 2; 3, 4], "MissingLocations", [0, 1; 0, 0]);
%!error <rmmissing: 'MissingLocations' must be a logical array of the same size as A>
%! rmmissing ([1, 2; 3, 4], "MissingLocations", false (1, 4));
%!error <rmmissing: 'MissingLocations' must be a logical array of the same size as A>
%! rmmissing ([], "MissingLocations", true);
%!error <rmmissing: unknown parameter 'XXX'> rmmissing ([1, 2; 3, 4], "XXX", 1)
