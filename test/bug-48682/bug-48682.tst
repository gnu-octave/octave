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

## A method defined in a classdef file shows its own usage, called either way.
%!error <Invalid call to length\.  Correct usage is:\n\n -- N = length \(OBJ\)> length (class_bug48682 (), 2)
%!error <Invalid call to length\.  Correct usage is:\n\n -- N = length \(OBJ\)> class_bug48682 ().length (2)

%!error <Invalid call to smeth\.  Correct usage is:\n\n -- class_bug48682\.smeth \(A\)> class_bug48682.smeth (1, 2)

## A method without help text shows its signature.
%!error <Invalid call to nohelp\.  Correct usage is:\n\nundocumented method: \[\] = nohelp \(obj, varargin\)> nohelp (class_bug48682 ())

## The constructor shows its own usage, or the class help if it has none.
%!error <Invalid call to class_bug48682\.  Correct usage is:\n\n -- OBJ = class_bug48682 \(X\)> class_bug48682 (1, 2)
%!error <Invalid call to class2_bug48682\.  Correct usage is:\n\n -- OBJ = class2_bug48682 \(X\)> class2_bug48682 (1, 2)
%!error <Invalid call to class3_bug48682\.  Correct usage is:\n\nundocumented constructor: obj = class3_bug48682 \(varargin\)> class3_bug48682 (1, 2)

## A classdef class in an @ folder and one in a namespace.
%!error <Invalid call to meth4\.  Correct usage is:\n\n -- meth4 \(OBJ\)> meth4 (class4_bug48682 ())
%!error <Invalid call to class4_bug48682\.  Correct usage is:\n\n -- OBJ = class4_bug48682 \(X\)> class4_bug48682 (1, 2)
%!error <Invalid call to meth5\.  Correct usage is:\n\n -- meth5 \(OBJ\)> meth5 (pkg_bug48682.class5_bug48682 ())
%!error <Invalid call to class5_bug48682\.  Correct usage is:\n\n -- OBJ = pkg_bug48682\.class5_bug48682 \(X\)> pkg_bug48682.class5_bug48682 (1, 2)

## The class still works after its constructor called print_usage.
%!test <*60729>
%! obj = class_bug48682 ();
%! try
%!   class_bug48682 (1, 2);
%! catch
%! end_try_catch
%! assert (value (obj), 7);
%! assert (any (strcmp (methods ("class_bug48682"), "value")));
