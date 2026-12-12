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

## The bug_69022.mex and bug_69022_duplicate.mex files are built by
## test/mex/module.mk from the same source file with the same command.
## mkoctfile --mex compiles a generated C file in a random temporary directory
## into every MEX file.  That directory must not end up in the output, or the
## two files (and their build IDs) would differ.

%!function bytes = read_bytes (file)
%!  fid = fopen (file, "rb");
%!  if (fid < 0)
%!    error ("unable to open %s", file);
%!  endif
%!  bytes = fread (fid, Inf, "uint8=>uint8");
%!  fclose (fid);
%! endfunction

%!assert (bug_69022 (), 1)

## Windows (PE) files contain a link timestamp, and macOS debug maps record
## the paths of the temporary object files, so compare byte for byte only
## where neither applies.
%!testif ; ! ispc () && ! ismac () <*69022>
%! f1 = file_in_loadpath ("bug_69022.mex");
%! f2 = file_in_loadpath ("bug_69022_duplicate.mex");
%! assert (! isempty (f1) && ! isempty (f2), "MEX files not found");
%! b1 = read_bytes (f1);
%! b2 = read_bytes (f2);
%! assert (! isempty (b1));
%! assert (isequal (b1, b2),
%!         "two builds of the same MEX file are not byte-identical");
