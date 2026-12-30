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

## A method of a classdef class, written three ways.
%!assert (! isempty (strfind (help ("PlainCls.zorkify"), "bravoword")))
%!assert (! isempty (strfind (help ("PlainCls/zorkify"), "bravoword")))
%!assert (! isempty (strfind (help ("PlainCls>zorkify"), "bravoword")))

## A property of a classdef class, written three ways.
%!assert (! isempty (strfind (help ("PlainCls.zcount"), "charlieword")))
%!assert (! isempty (strfind (help ("PlainCls/zcount"), "charlieword")))
%!assert (! isempty (strfind (help ("PlainCls>zcount"), "charlieword")))

## A class stored in an @ directory accepts the @ form as well.
%!assert (! isempty (strfind (help ("AtCls.ameth"), "echoword")))
%!assert (! isempty (strfind (help ("@AtCls/ameth"), "echoword")))
%!assert (! isempty (strfind (help ("AtCls/ameth"), "echoword")))
%!assert (! isempty (strfind (help ("AtCls>ameth"), "echoword")))

## An old-style class, whose methods are separate files, likewise.
%!assert (! isempty (strfind (help ("oldC.om"), "golfword")))
%!assert (! isempty (strfind (help ("@oldC/om"), "golfword")))
%!assert (! isempty (strfind (help ("oldC/om"), "golfword")))
%!assert (! isempty (strfind (help ("oldC>om"), "golfword")))

## A class in a namespace, method and property.
%!assert (! isempty (strfind (help ("pk.NsCls.m1"), "kiloword")))
%!assert (! isempty (strfind (help ("pk.NsCls/m1"), "kiloword")))
%!assert (! isempty (strfind (help ("pk.NsCls>m1"), "kiloword")))
%!assert (! isempty (strfind (help ("pk.NsCls.pcount"), "mikeword")))
%!assert (! isempty (strfind (help ("pk.NsCls>pcount"), "mikeword")))

## The local function of an ordinary file is reached by the greater-than sign,
## and only by it, because it is not a class member.  The doc string returned
## is the local function's own, not that of the file it lives in.
%!assert (! isempty (strfind (help ("subfun>helper"), "oscarword")))
%!assert (! isempty (strfind (help ("subfun"), "novemberword")))
%!error <not found> help ("subfun.helper")
%!error <not found> help ("subfun/helper")
%!error <not found> help ("subfun>nosuchlocalfunction")

## The @ form applies only to a class which really is in an @ directory.
%!error <not found> help ("@PlainCls/zorkify")

## which finds the file of a member written in any of the ways that help
## accepts, so that help can print it (bug #68965).
%!assert <*68965> (which ("PlainCls/zorkify"), which ("PlainCls"))
%!assert <*68965> (which ("PlainCls>zorkify"), which ("PlainCls"))
%!assert <*68965> (which ("PlainCls/zcount"), which ("PlainCls"))
%!assert <*68965> (which ("pk.NsCls/m1"), which ("pk.NsCls"))
%!assert <*68965> (which ("pk.NsCls>pcount"), which ("pk.NsCls"))
%!assert <*68965> (which ("oldC.om"), which ("@oldC/om"))
%!assert <*68965> (which ("oldC/om"), which ("@oldC/om"))
%!assert <*68965> (which ("oldC>om"), which ("@oldC/om"))
%!assert <*68965> (which ("AtCls.ameth"),
%!                 file_in_loadpath (fullfile ("@AtCls", "ameth.m")))
%!assert <*68965> (which ("subfun>helper"), which ("subfun"))
%!assert <*68965> (which ("subfun>nosuchlocalfunction"), "")
%!assert <*68965> (which ("subfun/helper"), "")

## which also finds a method defined in the classdef file of an @ directory
## through the @ form, as Matlab does, and reports that file.  help does not,
## as in Matlab.
%!assert (which ("@AtCls/inmeth"),
%!        file_in_loadpath (fullfile ("@AtCls", "AtCls.m")))
%!assert (which ("@AtCls/nosuchmethod"), "")
%!error <not found> help ("@AtCls/inmeth")

## @CLASS/CLASS names a classdef class stored in @CLASS, and only such a class.
%!assert (which ("@AtCls/AtCls"),
%!        file_in_loadpath (fullfile ("@AtCls", "AtCls.m")))
%!assert (! isempty (strfind (help ("@AtCls/AtCls"), "deltaword")))
%!assert (which ("@PlainCls/PlainCls"), "")
%!error <not found> help ("@PlainCls/PlainCls")

## help prints the file a member comes from, however the member is written.
%!test <*68965>
%! str = evalc ("help oldC.om");
%! assert (! isempty (strfind (str, "is a function from the file")));
%!test <*68965>
%! str = evalc ("help subfun>helper");
%! assert (! isempty (strfind (str, "is a function from the file")));

## Asking for help on a member must leave the class working.  A name of the
## form CLASS>MEMBER used to reparse the class file and discard every method
## the class had.
%!test
%! assert (zorkify (PlainCls ()), 0);
%! h = help ("PlainCls>zorkify");
%! assert (zorkify (PlainCls ()), 0);

## The same for a member which does not exist, which reached the same code.
%!test
%! assert (zorkify (PlainCls ()), 0);
%! fail ('help ("PlainCls>nosuchmember")');
%! assert (zorkify (PlainCls ()), 0);

## A method in a file of its own keeps that file once its class is loaded,
## both before and after the method is first called (bug #68965).
%!test <*68965>
%! file = file_in_loadpath (fullfile ("@AtCls", "ameth.m"));
%! obj = AtCls ();
%! assert (which ("AtCls.ameth"), file);
%! assert (which ("@AtCls/ameth"), file);
%! assert (! isempty (strfind (evalc ("help AtCls.ameth"), file)));
%! assert (ameth (obj), 1);
%! assert (which ("AtCls.ameth"), file);

## Neither form depends on whether the class is loaded.  The @ form names only
## a class stored in an @ directory.
%!test
%! obj = AtCls ();
%! assert (which ("@AtCls/inmeth"),
%!         file_in_loadpath (fullfile ("@AtCls", "AtCls.m")));
%! obj = PlainCls ();
%! assert (which ("@PlainCls/zorkify"), "");

## Asking for help on @CLASS/CLASS must leave a loaded class working.  For a
## class which declares no method in a file of its own, this used to read the
## classdef file again and discard every method the class had.
%!test
%! obj = AtInline ();
%! assert (imeth (obj), 4);
%! assert (! isempty (strfind (help ("@AtInline/AtInline"), "tangoword")));
%! assert (imeth (AtInline ()), 4);
%! assert (which ("@AtInline/AtInline"),
%!         file_in_loadpath (fullfile ("@AtInline", "AtInline.m")));

## help names a class as a class, since it prints the help of the class, and
## names its constructor and its methods as such.  which names a class by its
## constructor, as Matlab does.
%!test <*65259>
%! str = evalc ("help CtorCls");
%! assert (! isempty (strfind (str, "'CtorCls' is a class from the file")));
%! assert (! isempty (strfind (str, "limaword")));
%! assert (isempty (strfind (str, "novemberword")));
%!test <*65259>
%! str = evalc ("help CtorCls.CtorCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));
%! assert (! isempty (strfind (str, "novemberword")));
%!test <*65259>
%! str = evalc ("help CtorCls/CtorCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));
%! assert (! isempty (strfind (str, "novemberword")));
%!test <*65259>
%! str = evalc ("help CtorCls>CtorCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));
%! assert (! isempty (strfind (str, "novemberword")));
%!test <*65259>
%! str = evalc ("help @AtCls/AtCls");
%! assert (! isempty (strfind (str, "'@AtCls/AtCls' is a class from the file")));
%! assert (! isempty (strfind (str, "deltaword")));
%!test <*65259>
%! str = evalc ("help CtorCls.cmeth");
%! assert (! isempty (strfind (str, "is a class method from the file")));
%! assert (! isempty (strfind (str, "oscarword")));
%!test <*65259>
%! str = evalc ("which CtorCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));

## A class without a constructor of its own has a default one, also in a
## namespace.
%!test <*65259>
%! str = evalc ("help PlainCls.PlainCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));
%! assert (! isempty (strfind (str, "default constructor")));
%!test <*65259>
%! str = evalc ("which pk.NsCls.NsCls");
%! assert (! isempty (strfind (str, "is a class constructor from the file")));

## A variable hides the class, as it does for which.
%!test <*65259>
%! CtorCls = 1;
%! str = evalc ("help CtorCls");
%! assert (! isempty (strfind (str, "'CtorCls' is a variable")));
