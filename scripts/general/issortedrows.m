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
## @deftypefn  {} {@var{tf} =} issortedrows (@var{A})
## @deftypefnx {} {@var{tf} =} issortedrows (@var{A}, @var{column})
## @deftypefnx {} {@var{tf} =} issortedrows (@var{A}, @var{direction})
## @deftypefnx {} {@var{tf} =} issortedrows (@var{A}, @var{column}, @var{direction})
## @deftypefnx {} {@var{tf} =} issortedrows (@dots{}, "MissingPlacement", @var{mp})
## @deftypefnx {} {@var{tf} =} issortedrows (@dots{}, "ComparisonMethod", @var{cm})
## Return true if the rows of @var{A} are ordered as @code{sortrows} would
## order them.
##
## @var{column} selects and orders the columns to compare.  A positive column
## number selects @qcode{"ascend"} order and a negative column number selects
## @qcode{"descend"} order.
##
## @var{direction} may be @qcode{"ascend"} (default), @qcode{"descend"},
## @qcode{"monotonic"}, @qcode{"strictascend"}, @qcode{"strictdescend"}, or
## @qcode{"strictmonotonic"}, or a cell array holding a direction for each
## column compared.  A specified @var{direction} overrides the sign of the
## entries of @var{column}.  Neighbouring rows are compared column by column:
## the first column where they differ must be in its direction, while an equal
## value, or a missing one, in a @qcode{"strict"} column puts them out of order.
## A single @qcode{"monotonic"} @var{direction} requires all columns compared to
## run the same way, either ascending or descending; in a cell array, each
## @qcode{"monotonic"} column may run either way, but the same way throughout.
##
## The option @qcode{"MissingPlacement"} places a missing value (@code{NaN}) as
## for @code{sortrows}: @qcode{"auto"} (default), puts them last in ascending
## order and first in descending order.  The options @qcode{"first"} or
## @qcode{"last"} put NaN values in the requested location regardless of sorting
## order.  Two missing values are equal.
##
## The option @qcode{"ComparisonMethod"} chooses how the values of each column
## are compared, as for @code{sortrows}.  Valid values are @qcode{"auto"}
## (default), @qcode{"abs"} or @qcode{"real"}.
##
## @seealso{sortrows, issorted, sort, unique}
## @end deftypefn

function tf = issortedrows (A, varargin)

  if (nargin < 1)
    print_usage ();
  endif

  if (iscell (A))
    error ("issortedrows: input argument of type cell array is not supported");
  elseif (ndims (A) > 2)
    error ("issortedrows: A must be a vector or 2-dimensional matrix");
  endif

  valid = {"ascend", "descend", "monotonic", ...
           "strictascend", "strictdescend", "strictmonotonic"};
  [c, dirs, mp, cm] = __sortrows_args__ ("issortedrows", valid, varargin{:});

  if (! isempty (c))
    if (! isindex (abs (c), columns (A)))
      error ("issortedrows: COLUMN must contain integers with absolute values in the range [1, columns (A)]");
    endif
    cols = c(:).';
  else
    cols = 1:columns (A);
  endif

  ## A given direction overrides the sign of a column number, as in Matlab.
  one_direction = isscalar (dirs);
  if (isempty (dirs))
    dirs = repmat ({"ascend"}, 1, numel (cols));
    dirs(cols < 0) = {"descend"};
  elseif (isscalar (dirs))
    dirs = repmat (dirs, 1, numel (cols));
  elseif (numel (dirs) != numel (cols))
    error ("issortedrows: DIRECTION must hold one direction or one for each column");
  endif
  cols = abs (cols);

  strict = strncmp (dirs, "strict", 6);
  base = strrep (dirs, "strict", "");
  desc = strcmp (base, "descend");
  mono = strcmp (base, "monotonic");

  ## Nothing to compare: no rows, one row, or no columns to compare them by.
  if (rows (A) <= 1 || columns (A) == 0)
    tf = true;
    return;
  endif

  ## A single "monotonic" direction makes every column run the same way.
  if (one_direction && mono(1))
    none = false (size (cols));
    tf = (rows_in_order (A, cols, none, none, strict, mp, cm)
          || rows_in_order (A, cols, ! none, none, strict, mp, cm));
  else
    tf = rows_in_order (A, cols, desc, mono, strict, mp, cm);
  endif

endfunction

function tf = rows_in_order (A, cols, desc, mono, strict, mp, cm)

  ## Compare each pair of neighbouring rows column by column.  CMP is positive
  ## where the pair is out of order in that column, negative where it is in
  ## order and zero where the values are equal; a pair is decided by its first
  ## nonzero CMP.
  undecided = true (rows (A) - 1, 1);

  for j = 1:numel (cols)
    x = A(:, cols(j));
    miss = ismissing (x);
    if (strcmp (cm, "auto"))
      [~, ~, rk] = unique (x);
    else
      ## Rank the values in the order sort gives them under CM, equal values
      ## alike.
      [sx, o] = sort (x, "ComparisonMethod", cm);
      rk = zeros (rows (x), 1);
      rk(o) = cumsum ([1; full(sx(2:end) != sx(1:end-1))]);
    endif
    rk = rk(:);
    ma = miss(1:end-1);
    mb = miss(2:end);

    ## A MONO column runs descending only if ascending puts an undecided pair
    ## out of order.  The pairs left undecided are the same either way, so the
    ## choice cannot change the columns after it.
    if (mono(j))
      ways = [false, true];
    else
      ways = desc(j);
    endif

    for d = ways
      cmp = sign (rk(1:end-1) - rk(2:end));
      if (d)
        cmp = -cmp;
      endif

      ## A missing value goes first or last whatever the direction.
      first = (strcmp (mp, "first") || (strcmp (mp, "auto") && d));
      cmp(ma & mb) = 0;
      cmp(ma & ! mb) = 1 - 2*first;
      cmp(mb & ! ma) = 2*first - 1;

      if (! any (undecided & cmp > 0))
        break;
      endif
    endfor

    ## A missing value is not strictly ordered with anything.
    if (any (undecided & (cmp > 0 | (strict(j) & (cmp == 0 | ma | mb)))))
      tf = false;
      return;
    endif

    undecided &= (cmp == 0);
  endfor

  tf = true;

endfunction


%!assert (issortedrows ([1 2; 1 3; 2 1]))
%!assert (! issortedrows ([2 1; 1 3; 1 2]))
%!assert (! issortedrows ([1 2; 1 3; 2 1], 2))
%!assert (issortedrows ([1 2; 1 3; 2 1], [1 2]))
%!assert (! issortedrows ([1 2; 1 3; 2 1], [1 -2]))
%!assert (issortedrows ([1 2; 1 3; 2 1], "ascend"))
%!assert (! issortedrows ([1 2; 1 3; 2 1], "descend"))
%!assert (issortedrows (flipud ([1 2; 1 3; 2 1]), "descend"))
%!assert (issortedrows ([1 2; 1 3; 2 1], "monotonic"))
%!assert (issortedrows ([2 1; 1 3; 1 2], "monotonic"))
%!assert (issortedrows ([1 2; 1 3; 2 1], 1, "ascend"))
%!assert (! issortedrows ([1 2; 1 3; 2 1], 1, "descend"))

## "strict" constrains the first compared column, not the rows: the second
## column of A2 is not monotonic yet A2 is strictly ascending, while the rows
## of A4 are all distinct yet its repeated first column makes it not strict.
%!assert (issortedrows ([1 2; 2 1; 3 5], "strictascend"))
%!assert (! issortedrows ([1 2; 1 3; 2 5], "strictascend"))
%!assert (issortedrows ([1 2; 1 3; 2 5], 2, "strictascend"))
%!assert (! issortedrows ([1 2; 1 3; 2 5], 1, "strictascend"))
%!assert (! issortedrows ([1 1; 1 1], "strictascend"))
%!assert (issortedrows ([1 1; 1 1], "ascend"))
%!assert (issortedrows ([3 5; 2 3; 1 2], "strictdescend"))

## NaN orders after every number, as it does for sort.
%!assert (issortedrows ([1 2; 2 3; NaN 1]))
%!assert (! issortedrows ([1 2; NaN 1; 2 3]))
%!assert (! issortedrows ([NaN 1; 1 2; 2 3], "descend"))
%!assert (issortedrows ([NaN 1; 2 3; 1 2], "descend"))
%!assert (! issortedrows ([1 2; NaN 1], "descend"))
%!assert (! issortedrows ([1 NaN; 1 2]))
%!assert (issortedrows ([1 2; 1 NaN]))

## Values from Matlab R2024a
%!assert (issortedrows ([1 2; 2 1; 3 5], "strictmonotonic"))
%!assert (! issortedrows ([1 2; 1 2], "strictascend"))
%!assert (! issortedrows ([1 2; 1 3], [1 2], "strictascend"))
%!assert (! issortedrows ([1+2i 1; 1-2i 2]))
%!assert (issortedrows (int8 ([1 2; 3 4])))
%!assert (issortedrows ([1 2; 3 4], "Ascend"))
%!assert (issortedrows ([1 2; 1 0], {"ascend", "descend"}))
%!assert (! issortedrows ([1 2; 1 0], {"ascend"}))
%!assert (issortedrows ([1 2; 1 0], [1 2], {"ascend", "descend"}))
%!assert (issortedrows ([1 2; 1 0], {"monotonic", "descend"}))
%!assert (issortedrows ([2 1; 1 3], {"monotonic", "ascend"}))
%!assert (! issortedrows ([2 1; 1 3; 3 0], {"monotonic", "ascend"}))
%!assert (! issortedrows ([1 3; 1 2; 2 0], "monotonic"))
%!assert (! issortedrows ([2 2; 2 3; 1 0], "monotonic"))
%!assert (! issortedrows ([1 1 3; 1 2 2; 1 2 1; 2 0 0], "monotonic"))
%!assert (! issortedrows ([1 3; 1 2; 2 0], [1 -2], "monotonic"))
%!assert (issortedrows ([1 3; 1 2; 2 0], {"monotonic", "monotonic"}))
%!assert (! issortedrows ([1 3; 1 2; 2 0; 2 1], {"monotonic", "monotonic"}))
%!assert (! issortedrows ([1 3; 1 2; 2 0; 2 1], {"ascend", "monotonic"}))
%!assert (issortedrows (ones (2, 60), repmat ({"monotonic"}, 1, 60)))
%!assert (issortedrows ([1 2; 2 2], {"ascend", "strictascend"}))
%!assert (! issortedrows ([1 2; 1 2], {"ascend", "strictascend"}))
%!assert (! issortedrows ([1 2; 1 3], {"strictascend", "ascend"}))
%!assert (! issortedrows ([NaN 1; NaN 2], "strictascend"))
%!assert (! issortedrows ([1 NaN; 1 NaN], {"ascend", "strictascend"}))
%!assert (issortedrows ([1 0; 1 2; 0 5], -2, "ascend"))
%!assert (! issortedrows ([1 0; 1 2; 0 5], -2, "descend"))
%!assert (issortedrows ([1 0; 1 2; 0 5], [-2 1], {"ascend", "ascend"}))
%!assert (! issortedrows ([1 0; 1 2; 0 5], -2))
%!assert (issortedrows ([1 NaN; 2 0]))
%!assert (! issortedrows ([NaN 1; 2 0]))
%!assert (issortedrows ([NaN 1; 2 0], "descend"))
%!assert (issortedrows ([NaN 1; 2 0], "MissingPlacement", "first"))
%!assert (issortedrows ([NaN 1; 2 0], 1, "MissingPlacement", "first"))
%!assert (issortedrows ([2 0; NaN 1], "descend", "MissingPlacement", "last"))
%!assert (issortedrows ([1 2; 3 4], "Missing", "first"))
%!assert (! issortedrows ([1 2; NaN 3], "strictascend"))
%!assert (issortedrows ([1 2; NaN 3], {"ascend", "strictascend"}))
%!assert (! issortedrows ([1 2; NaN 3], {"strictascend", "ascend"}))
%!assert (! issortedrows ([NaN 1; 2 3], "strictascend",
%!                        "MissingPlacement", "first"))
%!assert (issortedrows ([1 NaN; 2 3], "strictascend"))
%!assert (! issortedrows ([1 NaN; 1 3], {"ascend", "strictascend"}))
%!assert (issortedrows ([1 2; NaN 3], 2, "strictascend"))

## ComparisonMethod: real values of equal magnitude in order of value, as for
## sortrows; other values as Matlab R2024a
%!assert (issortedrows ([-1 0; 1 0; -2 0], "ComparisonMethod", "abs"))
%!assert (! issortedrows ([1 0; -1 0], "ComparisonMethod", "abs"))
%!assert (issortedrows ([1+1i; 1+2i], "ComparisonMethod", "real"))
%!assert (! issortedrows ([1+2i; 1+1i], "ComparisonMethod", "real"))
%!assert (! issortedrows ([3 1; -3 0], 1, "ComparisonMethod", "abs"))
%!assert (issortedrows ([-3 0; 3 1], 1, "ComparisonMethod", "abs"))
%!assert (issortedrows ([3 1; -3 0], "descend", "ComparisonMethod", "abs"))
%!assert (issortedrows ([-1 0; 1 0], "strictascend", "C", "abs"))
%!assert (issortedrows ([2 0; 1 0; -1 0], "monotonic",
%!                      "ComparisonMethod", "abs"))
%!assert (! issortedrows ([2 0; -1 0; 1 0], "monotonic",
%!                        "ComparisonMethod", "abs"))
%!assert (issortedrows ([NaN 0; 1 0; -2 0], "ComparisonMethod", "abs",
%!                     "MissingPlacement", "first"))
%!assert (issortedrows (sparse ([0 1; -1 0; 2 0]), "ComparisonMethod", "abs"))

%!assert (issortedrows (zeros (0, 2)))
%!assert (issortedrows ([]))
%!assert (issortedrows ([1 2]))
%!assert (issortedrows ([1; 2; 3]))
%!assert (issortedrows (zeros (2, 0)))
%!assert (issortedrows (["ax"; "ay"; "bx"]))
%!assert (! issortedrows (flipud (["ax"; "ay"; "bx"])))
%!assert (issortedrows ([false true; true false]))

## Test input validation
%!error <Invalid call> issortedrows ()
%!error <issortedrows: input argument of type cell array is not supported>
%! issortedrows ({"a", "b"});
%!error <issortedrows: A must be a vector or 2-dimensional matrix>
%! issortedrows (ones (2, 2, 2));
%!error <issortedrows: C must be a numeric vector>
%! issortedrows (1, [1 2; 3 4])
%!error <issortedrows: DIRECTION must be a string or a cell array of strings>
%! issortedrows ([1 2; 3 4], 1, 2);
%!error <issortedrows: invalid DIRECTION 'bogus'>
%! issortedrows ([1 2; 3 4], "bogus");
%!error <issortedrows: DIRECTION must be the last argument>
%! issortedrows ([1 2; 3 4], "ascend", 1);
%!error <issortedrows: option 'MissingPlacement' requires a value>
%! issortedrows ([1 2; 3 4], "MissingPlacement");
%!error <issortedrows: 'MissingPlacement' must be "auto", "first", or "last">
%! issortedrows ([1 2; 3 4], "MissingPlacement", "middle");
%!error <issortedrows: 'ComparisonMethod' must be "auto", "abs", or "real">
%! issortedrows ([1 2; 3 4], "ComparisonMethod", "foo");
%!error <issortedrows: invalid option 'foo'>
%! issortedrows ([1 2; 3 4], "ascend", "foo", 1);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows ([1 2; 3 4], 3);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows ([1 2; 3 4], 0);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows ([1 2; 3 4], 1.5);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows (1, 5);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows (zeros (0, 2), 3);
%!error <issortedrows: COLUMN must contain integers with absolute values in the range \[1, columns \(A\)]>
%! issortedrows (zeros (2, 0), 1);
%!error <issortedrows: DIRECTION must hold one direction or one for each column>
%! issortedrows ([1 2; 1 0], {"ascend", "descend", "ascend"});
%!error <issortedrows: DIRECTION must hold one direction or one for each column>
%! issortedrows ([1 2], {"ascend", "descend", "ascend"});
%!error <issortedrows: DIRECTION must hold one direction or one for each column>
%! issortedrows (zeros (0, 2), {"ascend", "descend", "ascend"});
