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
## @deftypefn {} {[@var{c}, @var{dirs}, @var{mp}, @var{cm}] =} __sortrows_args__ (@var{who}, @var{valid}, @dots{})
## Undocumented internal function.
## @end deftypefn

## Parse the arguments that sortrows and issortedrows take after the matrix:
## an optional numeric column vector C, an optional direction, which is a word
## from VALID or a cell array of them, "MissingPlacement" with "auto",
## "first" or "last", and "ComparisonMethod" with "auto", "abs" or "real".
## Words and option names match in any case, and an option name may be
## shortened.  DIRS is empty when no direction is given; otherwise it is a row
## cell array of lower-case words.

function [c, dirs, mp, cm] = __sortrows_args__ (who, valid, varargin)

  c = [];
  dirs = {};
  mp = "auto";
  cm = "auto";

  n = numel (varargin);
  k = 1;

  if (k <= n && isnumeric (varargin{k}))
    c = varargin{k};
    k += 1;
    if (! isvector (c))
      error ("%s: C must be a numeric vector", who);
    endif
  endif

  if (k <= n)
    arg = varargin{k};
    if (iscellstr (arg) || isstring (arg))
      dirs = lower (cellstr (arg)(:).');
      k += 1;
    elseif (ischar (arg) && ! is_option (arg))
      dirs = {lower(arg)};
      k += 1;
    elseif (! ischar (arg))
      error ("%s: DIRECTION must be a string or a cell array of strings", who);
    endif

    for j = 1:numel (dirs)
      if (! any (strcmp (dirs{j}, valid)))
        error ("%s: invalid DIRECTION '%s'", who, dirs{j});
      endif
    endfor
  endif

  while (k <= n)
    name = varargin{k};
    if (! ischar (name) && ! isstring (name))
      error ("%s: DIRECTION must be the last argument", who);
    elseif (k == n)
      error ("%s: option '%s' requires a value", who, char (name));
    endif
    name = char (name);
    val = varargin{k+1};

    if (is_option (name, "missingplacement"))
      if (! (ischar (val) || isstring (val))
          || ! any (strcmpi (val, {"auto", "first", "last"})))
        error ("%s: 'MissingPlacement' must be \"auto\", \"first\", or \"last\"", who);
      endif
      mp = lower (char (val));
    elseif (is_option (name, "comparisonmethod"))
      if (! (ischar (val) || isstring (val))
          || ! any (strcmpi (val, {"auto", "abs", "real"})))
        error ("%s: 'ComparisonMethod' must be \"auto\", \"abs\", or \"real\"", who);
      endif
      cm = lower (char (val));
    else
      error ("%s: invalid option '%s'", who, name);
    endif

    k += 2;
  endwhile

endfunction

## True if NAME abbreviates option OPT, or any option when OPT is omitted.
function tf = is_option (name, opt)

  if (nargin < 2)
    tf = (is_option (name, "missingplacement")
          || is_option (name, "comparisonmethod"));
  else
    tf = (! isempty (name) && numel (name) <= numel (opt)
          && strncmpi (name, opt, numel (name)));
  endif

endfunction
