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

## Reading the help of a loaded class's file by its path leaves the class
## registered.
%!test <*60729>
%! obj = class_bug60729 ();
%! cls = metaclass (obj);
%! get_help_text (file_in_loadpath ("class_bug60729.m"));
%! assert (meta.class.fromName ("class_bug60729") == cls);
%! assert (any (strcmp (methods ("class_bug60729"), "value")));
%! assert (value (obj), 7);

## The help of a classdef file is that of its class, as for the name of the
## class: the class's doc string, else the constructor's, else the
## constructor's signature, else the default constructor.
%!test <*60729>
%! txt = get_help_text (file_in_loadpath ("class_bug60729.m"));
%! assert (! isempty (strfind (txt, "Class help.")));
%! assert (isempty (strfind (txt, "Constructor help.")));

%!test <*60729>
%! txt = get_help_text (file_in_loadpath ("class2_bug60729.m"));
%! assert (! isempty (strfind (txt, "Constructor help.")));

%!test <*60729>
%! txt = get_help_text (file_in_loadpath ("class3_bug60729.m"));
%! assert (txt, "undocumented constructor: obj = class3_bug60729 (varargin)");

%!test <*60729>
%! txt = get_help_text (file_in_loadpath ("class4_bug60729.m"));
%! assert (txt, "default constructor: obj = class4_bug60729 ()");

## The default constructor of a class in a namespace carries its namespace.
%!test <*60729>
%! file = file_in_loadpath ("+pkg_bug60729/class6_bug60729.m");
%! txt = get_help_text ("pkg_bug60729.class6_bug60729");
%! assert (get_help_text (file), txt);

## A constructor after an empty methods block and a static one.
%!test <*60729>
%! txt = get_help_text (file_in_loadpath ("class7_bug60729.m"));
%! assert (! isempty (strfind (txt, "Constructor help.")));

## A local function of a classdef file is not documented by the class.
%!test <*60729>
%! txt = get_help_text_from_file ("class_bug60729>localfcn_bug60729");
%! assert (isempty (strfind (txt, "Class help.")));

## A classdef class in an @ folder that declares an external method.
%!test <*60729>
%! obj = class5_bug60729 ();
%! file = file_in_loadpath ("@class5_bug60729/class5_bug60729.m");
%! txt = get_help_text (file);
%! assert (! isempty (strfind (txt, "Class help.")));
%! assert (value5 (obj), 5);

## CLASS.CLASS, CLASS/CLASS and CLASS>CLASS name the constructor of a classdef
## class in an @ folder.
%!test
%! txt = get_help_text ("class5_bug60729.class5_bug60729");
%! assert (! isempty (strfind (txt, "Constructor help.")));
%! assert (isempty (strfind (txt, "Class help.")));

%!test
%! txt = get_help_text ("class5_bug60729/class5_bug60729");
%! assert (! isempty (strfind (txt, "Constructor help.")));
%! assert (isempty (strfind (txt, "Class help.")));

%!test
%! txt = get_help_text ("class5_bug60729>class5_bug60729");
%! assert (! isempty (strfind (txt, "Constructor help.")));
%! assert (isempty (strfind (txt, "Class help.")));
