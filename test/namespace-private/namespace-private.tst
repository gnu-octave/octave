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

## A namespace directory has a private directory, visible to the functions
## defined in it.
%!assert (ns1.callpriv (), "ns1")

## Nesting does not change that: each level has its own.
%!assert (ns1.ns2.callpriv (), "ns2")

## The scope is the directory holding the private directory and nothing else.
## A namespace does not see the private directory of the folder above it.
%!assert (ns1.callabove ())

## A nested namespace does not see the enclosing namespace private directory.
%!assert (ns1.ns2.callabove ())

## A class directory inside a namespace has its own private directory.
%!assert (meth (ns1.ClassB ()), "clsb")

## It does not inherit the private directory of the namespace holding it.
%!assert (methabove (ns1.ClassB ()))

## A method resolves private functions against the directory of the file that
## defines it, not the directory of the object's class, so an inherited method
## keeps the private functions of the class it was defined in.
%!assert (basepriv (na.Base ()), "na")
%!assert (basepriv (nb.DerB ()), "na")

## A method defined by the subclass resolves against the subclass directory.
%!assert (ownpriv (nb.DerB ()), "nb")

## A handle to a private function of a namespace, saved and loaded once the
## function is no longer cached, finds the function again.
%!test
%! h = ns1.privhandle ();
%! file = [tempname() ".txt"];
%! unwind_protect
%!   save ("-text", file, "h");
%!   clear h
%!   clear functions
%!   load (file);
%!   assert (h (), "ns1");
%! unwind_protect_cleanup
%!   unlink (file);
%! end_unwind_protect

## The namespaces are those below a directory of the load path: a directory
## above it whose name starts with "+" is not one, even when a namespace of
## that name exists.  A private function of a namespace is still found, and a
## private function outside any namespace is still found in the top level.
%!test
%! base = tempname ();
%! proj = fullfile (base, "+nsp_above", "proj");
%! mkdir (fullfile (proj, "+nsp_inner", "private"));
%! mkdir (fullfile (proj, "+nsp_above"));
%! mkdir (fullfile (proj, "private"));
%! fid = fopen (fullfile (proj, "+nsp_inner", "private", "innerpriv.m"), "w");
%! fputs (fid, "function r = innerpriv ()\n  r = \"inner\";\nendfunction\n");
%! fclose (fid);
%! fid = fopen (fullfile (proj, "+nsp_inner", "innerhandle.m"), "w");
%! fputs (fid, "function r = innerhandle ()\n  r = @innerpriv;\nendfunction\n");
%! fclose (fid);
%! fid = fopen (fullfile (proj, "private", "toppriv.m"), "w");
%! fputs (fid, "function r = toppriv ()\n  r = \"top\";\nendfunction\n");
%! fclose (fid);
%! fid = fopen (fullfile (proj, "tophandle.m"), "w");
%! fputs (fid, "function r = tophandle ()\n  r = @toppriv;\nendfunction\n");
%! fclose (fid);
%! fid = fopen (fullfile (proj, "+nsp_above", "abovefcn.m"), "w");
%! fputs (fid, "function r = abovefcn ()\n  r = \"above\";\nendfunction\n");
%! fclose (fid);
%! file = [tempname() ".txt"];
%! addpath (proj);
%! unwind_protect
%!   h = nsp_inner.innerhandle ();
%!   g = tophandle ();
%!   save ("-text", file, "h", "g");
%!   clear h g
%!   clear functions
%!   load (file);
%!   assert (h (), "inner");
%!   assert (g (), "top");
%! unwind_protect_cleanup
%!   rmpath (proj);
%!   unlink (file);
%!   confirm_recursive_rmdir (false, "local");
%!   rmdir (base, "s");
%! end_unwind_protect
