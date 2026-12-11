## A name followed by a class in a properties block is a declaration, not a
## command.
%!test <*64739>
%! obj = class_bug64739 ();
%! assert ({obj.a, obj.b, obj.c, obj.d, double(obj.e), obj.f},
%!         {[], 5, 1, 2, 3, [0, 0]});

## A class in a namespace is declared by its full name, even when a part of
## the name is a keyword.
%!test <*64739>
%! obj = class_dotted_bug64739 ();
%! assert (class (obj.k), "pkg_bug64739.sub.dotted_bug64739");
%! assert (obj.k.v, 7);
%! assert (obj.m.keys (), {"a"});
%! assert ({class(obj.e), obj.e.v}, {"pkg_bug64739.events.kw_bug64739", 3});

%!test <*64739>
%! assert (bug64739_args_dotted (containers.Map ("a", 1)), uint64 (1));

## As in the list of superclasses, no part of the name may be a keyword.  The
## class is written to a temporary folder, as it does not parse.
%!error <function, method, class, and package names may not be keywords>
%! d = tempname ();
%! mkdir (d);
%! unwind_protect
%!   fid = fopen (fullfile (d, "kwdot_bug64739.m"), "w");
%!   fprintf (fid, "classdef kwdot_bug64739\n  properties\n");
%!   fprintf (fid, "    p pkg_bug64739.end\n  endproperties\nendclassdef\n");
%!   fclose (fid);
%!   addpath (d);
%!   kwdot_bug64739 ();
%! unwind_protect_cleanup
%!   rmpath (d);
%!   confirm_recursive_rmdir (false, "local");
%!   rmdir (d, "s");
%! end_unwind_protect

## A declaration on the same line as the keyword is a declaration too.
%!test <*64739>
%! obj = class_bug64739 ();
%! assert (obj.g, 4);

%!test <*64739>
%! assert (bug64739_args_oneline (3), 3);

## Command syntax still works in a method after the properties blocks.
%!test <*64739>
%! obj = class_bug64739 ();
%! assert (after_block (obj), 11);

## The same holds in an arguments block, and in the function body after it.
%!test <*64739>
%! assert (bug64739_args (1, 2), 3);
