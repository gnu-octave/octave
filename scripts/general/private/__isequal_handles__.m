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
## @deftypefn {} {@var{tf} =} __isequal_handles__ (@var{cmp}, @var{x}, @var{y})
## Undocumented internal function.
## @end deftypefn

## Compare two handle arrays of the same class and size with CMP, @isequal or
## @isequaln.  Elements that are the same handle are equal without comparing
## their properties.  Two distinct handles are compared by their properties,
## and a pair that is already being compared further up the recursion counts
## as equal, so that the comparison of objects that refer to each other ends.

function tf = __isequal_handles__ (cmp, x, y)

  ## The pairs of handles being compared, for each comparison function.
  persistent pairs = struct ();

  name = func2str (cmp);
  if (! isfield (pairs, name))
    pairs.(name) = cell (0, 2);
  endif

  tf = true;

  same = __same_handle__ (x, y);
  for i = find (! same(:)).'
    xi = builtin ("subsref", x, substruct ("()", {i}));
    yi = builtin ("subsref", y, substruct ("()", {i}));

    being_compared = false;
    for k = 1:rows (pairs.(name))
      if (__same_handle__ (xi, pairs.(name){k,1})
          && __same_handle__ (yi, pairs.(name){k,2}))
        being_compared = true;
        break;
      endif
    endfor
    if (being_compared)
      continue;
    endif

    pairs.(name)(end+1,:) = {xi, yi};
    unwind_protect
      warning ("off", "Octave:classdef-to-struct", "local");
      tf = cmp (builtin ("struct", xi), builtin ("struct", yi));
    unwind_protect_cleanup
      pairs.(name)(end,:) = [];
    end_unwind_protect

    if (! tf)
      break;
    endif
  endfor

endfunction
