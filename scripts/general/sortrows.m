########################################################################
##
## Copyright (C) 2000-2026 The Octave Project Developers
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
## @deftypefn  {} {[@var{s}, @var{i}] =} sortrows (@var{A})
## @deftypefnx {} {[@var{s}, @var{i}] =} sortrows (@var{A}, @var{c})
## @deftypefnx {} {[@var{s}, @var{i}] =} sortrows (@dots{}, @var{direction})
## @deftypefnx {} {[@var{s}, @var{i}] =} sortrows (@dots{}, "MissingPlacement", @var{mp})
## @deftypefnx {} {[@var{s}, @var{i}] =} sortrows (@dots{}, "ComparisonMethod", @var{cm})
## Sort the rows of the matrix @var{A} according to the order of the columns
## specified in @var{c}.
##
## By default (@var{c} omitted, or a particular column unspecified in @var{c})
## an ascending sort order is used.  However, if elements of @var{c} are
## negative then the corresponding column is sorted in descending order.  If
## the elements of @var{A} are strings then a lexicographical sort is used.
##
## @var{direction} is @qcode{"ascend"} or @qcode{"descend"}, or a cell array
## holding one of them for each column sorted.  A specified @var{direction}
## overrides the sign of the entry in @var{c}.
##
## The option @qcode{"MissingPlacement"} specifies where rows with a missing
## value (@code{NaN}) are placed during sorting: @qcode{"auto"} (default), puts
## them last in ascending order and first in descending order.  The values
## @qcode{"first"} or @qcode{"last"} put rows in the requested location
## regardless of sorting order.
##
## The option @qcode{"ComparisonMethod"} specifies how the values of each column
## are compared, as it does for @code{sort}.  With @qcode{"auto"} (default),
## real values are compared by value and complex values by magnitude and then by
## phase angle to break ties.  With @qcode{"abs"}, all values are compared by
## magnitude, and for real numbers their value to break ties.  With
## @qcode{"real"}, complex values are compared by real part, and those with
## equal real parts use their imaginary part to break ties.
##
## Example: sort by column 2 in descending order, then 3 in ascending order
##
## @example
## @group
## x = [ 7, 1, 4;
##       8, 3, 5;
##       9, 3, 6 ];
## sortrows (x, [-2, 3])
##    @xresult{} 8  3  5
##       9  3  6
##       7  1  4
## @end group
## @end example
##
## @seealso{sort, issortedrows}
## @end deftypefn

function [s, i] = sortrows (A, varargin)

  if (nargin < 1)
    print_usage ();
  endif

  [c, dirs, mp, cm] = __sortrows_args__ ("sortrows", {"ascend", "descend"},
                                         varargin{:});

  if (nargin > 1 && ! isempty (c))
    if (! isindex (abs (c), columns (A)))
      error ("sortrows: C must contain integers with absolute values in the range [1, columns (A)]");
    endif
    cols = c(:).';
  else
    cols = 1:columns (A);
  endif

  ## A given direction overrides the sign of a column number, as in Matlab.
  if (isempty (dirs))
    desc = (cols < 0);
  else
    if (isscalar (dirs))
      dirs = repmat (dirs, 1, numel (cols));
    elseif (numel (dirs) != numel (cols))
      error ("sortrows: DIRECTION must hold one direction or one for each column");
    endif
    desc = strcmp (dirs, "descend");
  endif
  cols = abs (cols);

  if (isempty (cols))
    i = (1:rows (A))';
  elseif (strcmp (mp, "auto") && strcmp (cm, "auto")
          && ! (issparse (A) || iscell (A))
          && (all (desc) || ! any (desc)))
    if (any (desc))
      i = __sort_rows_idx__ (A(:,cols), "descend");
    else
      i = __sort_rows_idx__ (A(:,cols), "ascend");
    endif
  else
    ## FIXME: Sparse matrices take this path until __sort_rows_idx__ handles
    ##        them.
    i = sort_rows_idx_generic (A, cols, desc, mp, cm);
  endif

  s = A(i,:);

endfunction

function i = sort_rows_idx_generic (m, cols, desc, mp, cm)

  ## Since sort is stable, sorting by the columns from last to first leaves
  ## rows that are equal in one column ordered by the next.
  i = (1:rows (m))';
  for j = numel (cols):-1:1
    M = m(i, cols(j));
    if (iscell (M) && ! iscellstr (M))
      M = cell2mat (M);
    endif
    if (desc(j))
      [~, idx] = sort (M, "descend",
                          "MissingPlacement", mp, "ComparisonMethod", cm);
    else
      [~, idx] = sort (M, "ascend",
                          "MissingPlacement", mp, "ComparisonMethod", cm);
    endif
    i = i(idx);
  endfor

endfunction


%!test
%! m = [1, 1; 1, 2; 3, 6; 2, 7];
%! c = [1, -2];
%! [x, idx] = sortrows (m, c);
%! [sx, sidx] = sortrows (sparse (m), c);
%! assert (x, [1, 2; 1, 1; 2, 7; 3, 6]);
%! assert (idx, [2; 1; 4; 3]);
%! assert (issparse (sx));
%! assert (x, full (sx));
%! assert (idx, sidx);

%!test
%! m = [1, 0, 0, 4];
%! c = 1;
%! [x, idx] = sortrows (m, c);
%! [sx, sidx] = sortrows (sparse (m), c);
%! assert (x, m);
%! assert (idx, 1);
%! assert (issparse (sx));
%! assert (x, full (sx));
%! assert (idx, sidx);

%!test <*42523>
%! C = {1, 2, "filename1";
%!      3, 4, "filename2";
%!      5, 6, "filename3"};
%! C2 = sortrows (C, -1);
%! assert (C2, flipud (C));

## Directions and MissingPlacement; values from Matlab R2024a
%!assert (sortrows ([3, 1; 1, 2; 2, 0], "descend"), [3, 1; 2, 0; 1, 2])
%!assert (sortrows ([3, 1; 1, 2; 1, 0], "DESCEND"), [3, 1; 1, 2; 1, 0])
%!assert (sortrows ([1, 2; 1, 0; 0, 5], {"ascend", "descend"}),
%!        [0, 5; 1, 2; 1, 0])
%!assert (sortrows ([1, 2; 1, 0; 0, 5], [2, 1], {"descend", "ascend"}),
%!        [0, 5; 1, 2; 1, 0])
%!assert (sortrows ([1, 2; 1, 0; 0, 5], [-2, 1], {"ascend", "ascend"}),
%!        [1, 0; 1, 2; 0, 5])
%!assert (sortrows ([1, 2; 1, 0; 0, 5], -2, "ascend"), [1, 0; 1, 2; 0, 5])
%!assert (sortrows ([1, 2; 1, 0], {"ascend"}), [1, 0; 1, 2])
%!assert (sortrows ([2; 1; 3], "descend"), [3; 2; 1])
%!assert (sortrows (int8 ([1, 2; -1, 0]), "descend"), int8 ([1, 2; -1, 0]))
%!assert (sortrows ([true, false; false, true], "descend"),
%!        [true, false; false, true])
%!test
%! [s, i] = sortrows ([1, 2; 1, 0; 0, 5], {"ascend", "descend"});
%! assert (i, [3; 1; 2]);
%!shared A
%! A = [NaN, 1; 2, 0; 1, 3];
%!assert (sortrows (A), [1, 3; 2, 0; NaN, 1])
%!assert (sortrows (A, "descend"), [NaN, 1; 2, 0; 1, 3])
%!assert (sortrows (A, "MissingPlacement", "auto"), [1, 3; 2, 0; NaN, 1])
%!assert (sortrows (A, "MissingPlacement", "first"), [NaN, 1; 1, 3; 2, 0])
%!assert (sortrows (A, "descend", "MissingPlacement", "last"),
%!        [2, 0; 1, 3; NaN, 1])
%!assert (sortrows (A, "missingplacement", "FIRST"), [NaN, 1; 1, 3; 2, 0])
%!assert (sortrows (A, "Missing", "first"), [NaN, 1; 1, 3; 2, 0])
%!test
%! [s, i] = sortrows (A, "MissingPlacement", "first");
%! assert (i, [1; 3; 2]);
%!assert (sortrows ([1, NaN; 1, 2; 1, 0], 2, "MissingPlacement", "first"),
%!        [1, NaN; 1, 0; 1, 2])
%!assert (sortrows ([1, NaN; 1, 2; 1, 0], -2, "MissingPlacement", "first"),
%!        [1, NaN; 1, 2; 1, 0])
%!assert (sortrows ([NaN, 1; NaN, 0; 1, 3], "MissingPlacement", "first"),
%!        [NaN, 0; NaN, 1; 1, 3])
%!assert (sortrows ({"b", "x"; "a", "z"}, "descend"), {"b", "x"; "a", "z"})

## ComparisonMethod: real values of equal magnitude in order of value, as for
## sort; other values as Matlab R2024a
%!assert (sortrows ([1, -2; -1, 1; 1, 1], "ComparisonMethod", "abs"),
%!        [-1, 1; 1, 1; 1, -2])
%!test
%! [s, i] = sortrows ([2, 1; -2, 0; 1, 5], 1, "ComparisonMethod", "abs");
%! assert (s, [1, 5; -2, 0; 2, 1]);
%! assert (i, [3; 2; 1]);
%!test
%! [s, i] = sortrows ([2, 1; -2, 0; 1, 5], -1, "ComparisonMethod", "abs");
%! assert (s, [2, 1; -2, 0; 1, 5]);
%! assert (i, [1; 2; 3]);
%!assert (sortrows ([1+1i, 0; 1-1i, 1; 0, 2], "ComparisonMethod", "real"),
%!        [0, 2; 1-1i, 1; 1+1i, 0])
%!assert (sortrows ([1; -3; 2], "descend", "ComparisonMethod", "abs"),
%!        [-3; 2; 1])
%!assert (sortrows ([NaN; -3; 2], "ComparisonMethod", "abs",
%!                  "MissingPlacement", "first"), [NaN; 2; -3])
%!assert (sortrows ([1, -2; 1, 1], {"ascend", "descend"}, "C", "abs"),
%!        [1, -2; 1, 1])
%!assert (sortrows (sparse ([0, 1; -3, 0; 2, 1]), "ComparisonMethod", "abs"),
%!        sparse ([0, 1; 2, 1; -3, 0]))

## Test input validation
%!error <Invalid call> sortrows ()
%!error <sortrows: DIRECTION must be a string or a cell array of strings>
%! sortrows ([1, 2; 3, 4], 1, 2);
%!error <sortrows: invalid DIRECTION 'up'> sortrows ([1, 2; 3, 4], "up")
%!error <sortrows: DIRECTION must be the last argument>
%! sortrows ([1, 2; 3, 4], "ascend", 1);
%!error <sortrows: option 'MissingPlacement' requires a value>
%! sortrows ([1, 2; 3, 4], "MissingPlacement");
%!error <sortrows: 'MissingPlacement' must be "auto", "first", or "last">
%! sortrows ([1, 2; 3, 4], "MissingPlacement", "middle");
%!error <sortrows: 'ComparisonMethod' must be "auto", "abs", or "real">
%! sortrows ([1, 2; 3, 4], "ComparisonMethod", "foo");
%!error <sortrows: invalid option 'foo'>
%! sortrows ([1, 2; 3, 4], "ascend", "foo", 1);
%!error <sortrows: C must be a numeric vector> sortrows (1, ones (2,2))
%!error <sortrows: C must contain integers with absolute values in the range>
%! sortrows (1, 0);
%!error <sortrows: C must contain integers with absolute values in the range>
%! sortrows (1, -2);
%!error <sortrows: DIRECTION must hold one direction or one for each column>
%! sortrows ([1, 2; 3, 4], {"ascend", "descend", "ascend"});
