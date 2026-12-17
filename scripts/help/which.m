########################################################################
##
## Copyright (C) 2009-2026 The Octave Project Developers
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
## @deftypefn  {} {} which @var{name} @dots{}
## @deftypefnx {} {} which @var{name} -all
## @deftypefnx {} {[@var{str}, @dots{}] =} which ('@var{name}', @dots{})
## @deftypefnx {} {[@var{str}, @var{annotation}] =} which ('@var{name}', '-all')
## Display the type of each @var{name}.
##
## If @var{name} is defined from a function file, the full name of the file is
## also displayed.
##
## Given the @qcode{"-all"} option, report every definition of @var{name} that
## is reachable rather than only the one that would be used.  The definition in
## effect is listed first, followed by the definitions it shadows in load path
## order, followed by the class methods that overload @var{name}.  A method is
## not marked as shadowed by a function of the same name, because an object of
## its class still dispatches to it.  The methods include those in class
## directories inside namespaces, and, for the classes already loaded, those
## defined in classdef files.
##
## When @var{name} is also a variable in the calling scope, the variable hides
## every definition: it is reported first as @qcode{"variable"}, the remaining
## entries are all marked as shadowed, and the class methods sort ahead of the
## functions.
##
## Given @code{@var{file}>@var{local}}, the local function @var{local} of
## @var{file} is reported first.  It hides every other definition of
## @var{local}, even from an object, so the rest are all marked as shadowed and
## the class methods sort ahead of the functions.  When @var{file} has no local
## function @var{local}, the result is that for @var{local}, as it is without
## the option.  A class member, written as @code{@var{class}.@var{method}},
## @code{@var{class}/@var{method}}, @code{@@@var{class}/@var{method}}, or
## @code{+@var{namespace}/@@@var{class}/@var{method}}, gives that member
## alone.
##
## With @qcode{"-all"} the result is always a cell array of strings, even when
## @var{name} has a single definition, and it is empty when @var{name} has
## none.  A second output returns the annotation shown beside each entry: the
## class of a method, the file of a local function, or whether the entry is
## shadowed.  It is empty for a function or file in effect.  Without the
## option, the result is a character string as before.
##
## The @qcode{"-all"} option applies to a single @var{name}.  Matlab accepts
## several and silently reports only the first; Octave reports the first as
## well, but warns that the others were ignored
## (@qcode{"Octave:which:ignoring-extra-names"}).
## @seealso{help, lookfor}
## @end deftypefn

function varargout = which (varargin)

  if (nargin == 0 || ! iscellstr (varargin))
    print_usage ();
  endif

  if (any (isall = strcmpi (varargin, "-all")))
    names = varargin(! isall);

    if (isempty (names))
      print_usage ();
    endif

    ## Matlab accepts more than one NAME here and silently reports only the
    ## first.  Report the first as well, but say that the rest were dropped.
    if (numel (names) > 1)
      warning ("Octave:which:ignoring-extra-names",
               "which: only the first NAME is used with '-all'\n");
    endif

    ## The variable check belongs here: inside a subfunction "caller" would
    ## name which itself rather than the scope the user asked about.
    isvar = evalin ("caller",
                    ['exist ("' undo_string_escapes(names{1}) '", "var")'], "");

    varargout = which_all (names{1}, ! isempty (isvar) && isvar, nargout);
    return;
  endif

  ## No '-all' option given
  m = __which__ (varargin{:});

  ## Check whether each name is a variable, variables take precedence over
  ## functions in name resolution.
  for i = 1:nargin
    m(i).is_variable = evalin ("caller",
                               ['exist ("' undo_string_escapes(m(i).name) '", "var")'], "");
    if (m(i).is_variable)
      m(i).file = "variable";
    endif
  endfor

  if (nargout == 0)
    for i = 1:nargin
      if (m(i).is_variable)
        printf ("'%s' is a variable\n", m(i).name);
      elseif (isempty (m(i).file))
        if (! isempty (m(i).type))
          printf ("'%s' is a %s\n",
                  m(i).name, m(i).type);
        endif
      else
        if (isempty (m(i).type))
          if (isfolder (m(i).file))
            printf ("'%s' is the directory %s\n",
                    m(i).name, m(i).file);
          else
            printf ("'%s' is the file %s\n",
                    m(i).name, m(i).file);
          endif
        else
          printf ("'%s' is a %s from the file %s\n",
                  m(i).name, m(i).type, m(i).file);
        endif
      endif
    endfor
  else
    varargout = {m.file};
    ## Return type, instead of "", for built-in classes (bug #50541).
    ## FIXME: remove code if __which__ is updated to return path for classes
    idx = find (cellfun ("isempty", varargout));
    if (idx)
      varargout(idx) = m(idx).type;
    endif
  endif

endfunction

function retval = which_all (name, isvar, numargout)

  if (numargout > 2)
    error ("which: too many output arguments for the '-all' option");
  endif

  m = __which__ (name, "-all");

  files = m.file(:);
  types = m.type(:);

  ## Report a built-in the way Matlab reports one.
  for i = 1:numel (files)
    if (strcmp (types{i}, "built-in function") && ! isempty (files{i}))
      files{i} = ["built-in (" files{i} ")"];
    endif
  endfor

  ## A definition with no file of its own reports its type (bug #50541).
  idx = find (cellfun ("isempty", files));
  files(idx) = types(idx);

  ## __which__ tags a method as "method:CLASS" so that it cannot be confused
  ## with the "class method" reported for a classdef member, and the local
  ## function of FILE>LOCAL, which can only come first, as "local:FILE".
  islocal = ! isempty (types) && strncmp (types{1}, "local:", 6);
  ismeth = strncmp (types, "method:", 7);
  fidx = find (! ismeth);
  midx = find (ismeth);

  annot = repmat ({""}, size (files));

  ## Only the definition in effect is unshadowed, and a variable hides even
  ## that one.  A method keeps working through its own class, so it is marked
  ## only when a variable or a local function hides the name outright.
  for i = 1:numel (fidx)
    if (isvar || i > 1)
      annot{fidx(i)} = "Shadowed";
    endif
  endfor

  if (islocal)
    annot{1} = ["Local function of " types{1}(7:end)];
  endif

  for i = 1:numel (midx)
    cls = types{midx(i)}(8:end);
    if (isvar || islocal)
      annot{midx(i)} = ["Shadowed " cls " method"];
    else
      annot{midx(i)} = [cls " method"];
    endif
  endfor

  ## Under a variable or a local function, the methods sort ahead of the
  ## functions.
  if (isvar)
    ord = [midx; fidx];
  elseif (islocal)
    ord = [fidx(1); midx; fidx(2:end)];
  else
    ord = [fidx; midx];
  endif

  files = files(ord);
  annot = annot(ord);

  ## The display names the local function beside its file.
  shown = files;
  if (islocal)
    shown{1} = [files{1} " (" name(find (name == ">", 1) + 1:end) ")"];
  endif

  if (isvar)
    files = [{"variable"}; files];
    shown = [{"variable"}; shown];
    annot = [{""}; annot];
  endif

  if (numargout == 0)
    if (isvar)
      printf ("%s is a variable.\n", name);
      first = 2;
    else
      first = 1;
    endif

    if (numel (files) >= first)
      w = max (cellfun ("length", shown(first:end)));
      for i = first:numel (files)
        if (isempty (annot{i}))
          printf ("%s\n", shown{i});
        else
          printf ("%-*s  %% %s\n", w, shown{i}, annot{i});
        endif
      endfor
    endif

    retval = {};
  else
    if (isempty (files))
      retval = {{}};
    else
      retval = {files};
    endif

    if (numargout > 1)
      if (isempty (annot))
        retval{2} = {};
      else
        retval{2} = annot;
      endif
    endif
  endif

endfunction


%!test
%! str = which ("ls");
%! assert (str(end-17:end), fullfile ("miscellaneous", "ls.m"));
%!test
%! str = which ("fftw");
%! assert (str(end-7:end), "fftw.oct");
%!assert <*49434> (which ("inputParser"), file_in_loadpath ("inputParser.m"))
%!test
%! x = 3;
%! str = which ("x");
%! assert (str, "variable");

%!assert (which ("__NO_SUCH_NAME__"), "")

%!test
%! str = which ("fftw");
%! assert (str(end-7:end), "fftw.oct");
%! fftw = 12;
%! str = which ("fftw");
%! assert (str, "variable");
%! clear fftw;
%! str = which ("fftw");
%! assert (str(end-7:end), "fftw.oct");

%!error <Invalid call> which ()
%!error <Invalid call> which (1)
%!error <Invalid call> which ("-all")

## Fixture for the "-all" tests: two load path directories holding a shadowing
## pair of wafcn.m, and an old-style class method in the *later* directory so
## that method placement cannot be confused with plain load path order.
%!function __which_write__ (fname, body)
%!  fid = fopen (fname, "w");
%!  fputs (fid, body);
%!  fclose (fid);
%!endfunction

%!function root = __which_setup__ ()
%!  root = tempname ();
%!  d1 = fullfile (root, "aa");
%!  d2 = fullfile (root, "bb");
%!  mkdir (root);
%!  mkdir (d1);
%!  mkdir (d2);
%!  mkdir (fullfile (d2, "@wacls"));
%!  __which_write__ (fullfile (d1, "wafcn.m"),
%!                   "function y = wafcn ()\n  y = 1;\nendfunction\n");
%!  __which_write__ (fullfile (d2, "wafcn.m"),
%!                   "function y = wafcn ()\n  y = 2;\nendfunction\n");
%!  __which_write__ (fullfile (d2, "@wacls", "wacls.m"),
%!                   ["function obj = wacls ()\n  obj.x = 1;\n", ...
%!                    "  obj = class (obj, 'wacls');\nendfunction\n"]);
%!  __which_write__ (fullfile (d2, "@wacls", "wafcn.m"),
%!                   "function y = wafcn (obj)\n  y = 3;\nendfunction\n");
%!  __which_write__ (fullfile (d1, "wasolo.m"),
%!                   "function y = wasolo ()\n  y = 1;\nendfunction\n");
%!  __which_write__ (fullfile (d1, "wasub.m"),
%!                   ["function y = wasub ()\n  y = wafcn ();\n", ...
%!                    "endfunction\n", ...
%!                    "function y = wafcn ()\n  y = 4;\nendfunction\n"]);
%!  mkdir (fullfile (d2, "+wans"));
%!  mkdir (fullfile (d2, "+wans", "@wacns"));
%!  __which_write__ (fullfile (d2, "+wans", "@wacns", "wacns.m"),
%!                   "classdef wacns\nendclassdef\n");
%!  __which_write__ (fullfile (d2, "+wans", "@wacns", "wanfcn.m"),
%!                   "function y = wanfcn (obj)\n  y = 5;\nendfunction\n");
%!  __which_write__ (fullfile (d1, "wanfcn.m"),
%!                   "function y = wanfcn ()\n  y = 6;\nendfunction\n");
%!  addpath (d1);
%!  addpath (d2);
%!endfunction

%!function __which_cleanup__ (root)
%!  confirm_recursive_rmdir (false, "local");
%!  rmpath (fullfile (root, "aa"));
%!  rmpath (fullfile (root, "bb"));
%!  sts = rmdir (root, "s");
%!endfunction

## "-all" always returns a cell array, even for a single definition, while the
## plain call still returns a character string.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   r = which ("wasolo", "-all");
%!   assert (iscellstr (r));
%!   assert (size (r), [1, 1]);
%!   assert (ischar (which ("wasolo")));
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A name with no definition gives an empty cell array.
%!assert <*32088> (which ("__NO_SUCH_NAME__", "-all"), {})

## Shadowed definitions follow the one in effect in load path order, and the
## class methods that overload the name follow both.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   r = which ("wafcn", "-all");
%!   assert (numel (r), 3);
%!   assert (canonicalize_file_name (r{1}),
%!           canonicalize_file_name (fullfile (root, "bb", "wafcn.m")));
%!   assert (canonicalize_file_name (r{2}),
%!           canonicalize_file_name (fullfile (root, "aa", "wafcn.m")));
%!   assert (canonicalize_file_name (r{3}),
%!           canonicalize_file_name (fullfile (root, "bb", "@wacls",
%!                                             "wafcn.m")));
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## The first entry is always what a plain "which" reports.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   r = which ("wafcn", "-all");
%!   assert (r{1}, which ("wafcn"));
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A second output reports the annotation of each entry, empty for the entry
## in effect.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   [r, a] = which ("wafcn", "-all");
%!   assert (numel (a), numel (r));
%!   assert (a{1}, "");
%!   assert (a{2}, "Shadowed");
%!   assert (a{3}, "wacls method");
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A variable hides every definition: it is reported first, the methods sort
## ahead of the functions, and every remaining entry is marked as shadowed.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   wafcn = 10;
%!   [r, a] = which ("wafcn", "-all");
%!   assert (numel (r), 4);
%!   assert (r{1}, "variable");
%!   assert (canonicalize_file_name (r{2}),
%!           canonicalize_file_name (fullfile (root, "bb", "@wacls",
%!                                             "wafcn.m")));
%!   assert (a{2}, "Shadowed wacls method");
%!   assert (a{3}, "Shadowed");
%!   assert (a{4}, "Shadowed");
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A method in a class directory inside a namespace is listed with its
## namespace, whether or not its class is loaded.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   [r, a] = which ("wanfcn", "-all");
%!   assert (numel (r), 2);
%!   assert (canonicalize_file_name (r{2}),
%!           canonicalize_file_name (fullfile (root, "bb", "+wans", "@wacns",
%!                                             "wanfcn.m")));
%!   assert (a, {""; "wans.wacns method"});
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A class member, written in any of the accepted ways, is the one entry and
## is annotated as a method of its class.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   f = fullfile (root, "bb", "@wacls", "wafcn.m");
%!   [r, a] = which ("@wacls/wafcn", "-all");
%!   assert (canonicalize_file_name (r{1}), canonicalize_file_name (f));
%!   assert (a, {"wacls method"});
%!   assert (which ("wacls/wafcn", "-all"), r);
%!   assert (which ("wacls.wafcn", "-all"), r);
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   f = fullfile (root, "bb", "+wans", "@wacns", "wanfcn.m");
%!   [r, a] = which ("+wans/@wacns/wanfcn", "-all");
%!   assert (canonicalize_file_name (r{1}), canonicalize_file_name (f));
%!   assert (a, {"wans.wacns method"});
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## A local function comes first and hides every other definition of its name,
## and the methods sort ahead of the functions.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   [r, a] = which ("wasub>wafcn", "-all");
%!   assert (numel (r), 4);
%!   assert (canonicalize_file_name (r{1}),
%!           canonicalize_file_name (fullfile (root, "aa", "wasub.m")));
%!   assert (canonicalize_file_name (r{2}),
%!           canonicalize_file_name (fullfile (root, "bb", "@wacls",
%!                                             "wafcn.m")));
%!   assert (canonicalize_file_name (r{3}),
%!           canonicalize_file_name (fullfile (root, "bb", "wafcn.m")));
%!   assert (canonicalize_file_name (r{4}),
%!           canonicalize_file_name (fullfile (root, "aa", "wafcn.m")));
%!   assert (a, {"Local function of wasub"; "Shadowed wacls method";
%!               "Shadowed"; "Shadowed"});
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## FILE>NAME is NAME as FILE sees it, so without a local function NAME it is
## NAME itself, with or without the option.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   assert (which ("wasub>wanfcn"), which ("wanfcn"));
%!   assert (which ("wasub>wanfcn", "-all"), which ("wanfcn", "-all"));
%!   [~, a] = which ("wasub>wanfcn", "-all");
%!   assert (a, {""; "wans.wacns method"});
%!   assert (which ("wasub>__NO_SUCH_NAME__"), "");
%!   assert (which ("wasub>__NO_SUCH_NAME__", "-all"), {});
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## The option is recognized whatever its case and wherever it appears.
%!test <*32088>
%! root = __which_setup__ ();
%! unwind_protect
%!   r = which ("wafcn", "-all");
%!   assert (which ("wafcn", "-ALL"), r);
%!   assert (which ("wafcn", "-All"), r);
%!   assert (which ("-all", "wafcn"), r);
%! unwind_protect_cleanup
%!   __which_cleanup__ (root);
%! end_unwind_protect

## Matlab drops the extra names silently; Octave reports the first one too,
## but says so.
%!warning <only the first NAME is used with '-all'>
%! which ("__NO_SUCH_NAME__", "__NO_SUCH_NAME_2__", "-all");

%!error <too many output arguments>
%! [a, b, c] = which ("__NO_SUCH_NAME__", "-all")
