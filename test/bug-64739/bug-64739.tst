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

## Property validation: a declared class, size and validation functions are
## enforced on every assignment, in that order.  Values from Matlab R2024a.

## Implicit default values: with no size an empty array of the class, with a
## size an array of that size.
%!test <*64739>
%! o = class_val_bug64739 ();
%! assert (o.D, []);
%! assert (o.S, 0);
%! assert (o.R, [0, 0, 0]);
%! assert (o.RC, zeros (1, 0));
%! assert (o.C, zeros (0, 1));
%! assert (o.M, zeros (2, 2));
%! assert (o.P, zeros (2, 0));
%! assert (o.I8, int8 ([]));
%! assert (o.L, logical ([]));
%! assert (o.Ch, "");
%! assert (o.Ce, {});
%! assert (isstruct (o.Sr) && isempty (o.Sr), true);
%! assert ({class(o.En), size(o.En)}, {"enum_bug64739", [0, 0]});
%! assert ({class(o.Ob), size(o.Ob)}, {"base_bug64739", [0, 0]});
%! assert ({class(o.Mp), o.Mp.Count}, {"containers.Map", uint64(0)});

%!test <*64739>
%! o = class_sized_bug64739 ();
%! assert (o.En == enum_bug64739.High, true);
%! assert ({class(o.Ob), size(o.Ob), o.Ob(2).x}, {"base_bug64739", [1, 2], 1});
%! assert (double (o.Ch), [0, 0, 0]);
%! assert (o.L, false);
%! assert (o.Ce, {[]});
%! assert ({size(o.Sr), numfields(o.Sr)}, {[1, 1], 0});

## A function_handle property with no size starts empty, as without a class;
## Octave has no empty array of function handles.
%!test <*64739>
%! o = class_fh_bug64739 ();
%! assert (o.f, []);

## Default values are validated when the first object is made.
%!test <*64739>
%! mc = ?class_baddef_bug64739;
%! assert (mc.Name, "class_baddef_bug64739");
%!error <^default value of property 'p' of class 'class_baddef_bug64739': value must be a scalar>
%! class_baddef_bug64739 ();
%!error <implicit default value of property 'p' of class 'class_nodefpos_bug64739': p must be positive; found 1 elements that were not: values 0>
%! class_nodefpos_bug64739 ();
%!error <implicit default value of property 'f' of class 'class_fh11_bug64739': unable to construct a default value of class function_handle>
%! class_fh11_bug64739 ();
%!error <implicit default value of property 'p' of class 'class_typo_bug64739': class 'no_such_class_bug64739' is undefined or does not support property validation>
%! class_typo_bug64739 ();
%!error <^default value of property 'K' of class 'class_const_bug64739': value must be a scalar>
%! class_const_bug64739.K;
%!error <property 'p' of class 'class_anonval_bug64739': a validator must be the name of a function or a call to one>
%! class_anonval_bug64739 ();

## The value is converted to the declared class.
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.D = int8 (5);
%! assert (o.D, 5);
%! o.D = single (2);
%! assert (o.D, 2);
%! o.D = 'a';
%! assert (o.D, 97);
%! o.D = true;
%! assert (o.D, 1);
%! o.D = 1+2i;
%! assert (o.D, 1+2i);
%! o.D = int8 ([1, 2]);
%! assert (o.D, [1, 2]);
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.I8 = 300;
%! assert (o.I8, int8 (127));
%! o.I8 = -300;
%! assert (o.I8, int8 (-128));
%! o.I8 = 2.5;
%! assert (o.I8, int8 (3));
%! o.I8 = -2.5;
%! assert (o.I8, int8 (-3));
%! o.I8 = NaN;
%! assert (o.I8, int8 (0));
%! o.I8 = 'a';
%! assert (o.I8, int8 (97));
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.L = 2;
%! assert (o.L, true);
%! o.L = 0.5;
%! assert (o.L, true);
%! o.L = 'a';
%! assert (o.L, true);
%! o.L = int8 (3);
%! assert (o.L, true);
%! o.Ch = 65;
%! assert (o.Ch, 'A');
%! o.Ch = {'a'};
%! assert (o.Ch, 'a');
%! o.Ce = [];
%! assert (o.Ce, {});
%! o.Sr = [];
%! assert (isstruct (o.Sr) && isempty (o.Sr), true);

## An empty numeric, logical or char array converts to an empty cell or
## struct array of the same size.
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Ce = zeros (0, 3);
%! assert (o.Ce, cell (0, 3));
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Ce = single (zeros (0, 0, 2));
%! assert (o.Ce, cell (0, 0, 2));
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Ce = '';
%! assert (o.Ce, {});
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Sr = int8 (zeros (1, 0));
%! assert ({class(o.Sr), size(o.Sr)}, {"struct", [1, 0]});
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Sr = sparse (false (0, 1));
%! assert ({class(o.Sr), size(o.Sr)}, {"struct", [0, 1]});
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Sr = char (zeros (0, 1));
%! assert ({class(o.Sr), size(o.Sr)}, {"struct", [0, 1]});

%!test <*64739>
%! o = class_val_bug64739 ();
%! o.En = 'medium';
%! assert (o.En == enum_bug64739.Medium, true);
%! o.Ob = sub_bug64739 ();
%! assert (class (o.Ob), "sub_bug64739");
%! o.Ob = conv_bug64739 ();
%! assert ({class(o.Ob), o.Ob.x}, {"base_bug64739", 5});
%!error <property 'D' of class 'class_val_bug64739': value must be of type double or be convertible to double>
%! o = class_val_bug64739 ();
%! o.D = {1};
%!error <property 'I8' of class 'class_val_bug64739': value must be of type int8 or be convertible to int8>
%! o = class_val_bug64739 ();
%! o.I8 = 1+2i;
%!error <property 'L' of class 'class_val_bug64739': value must be of type logical or be convertible to logical>
%! o = class_val_bug64739 ();
%! o.L = NaN;
%!error <property 'Ce' of class 'class_val_bug64739': value must be of type cell or be convertible to cell>
%! o = class_val_bug64739 ();
%! o.Ce = 5;
%!error <property 'Sr' of class 'class_val_bug64739': value must be of type struct or be convertible to struct>
%! o = class_val_bug64739 ();
%! o.Sr = 5;
%!error <property 'Ce' of class 'class_val_bug64739': value must be of type cell or be convertible to cell>
%! o = class_val_bug64739 ();
%! o.Ce = struct ([]);
%!error <property 'Sr' of class 'class_val_bug64739': value must be of type struct or be convertible to struct>
%! o = class_val_bug64739 ();
%! o.Sr = {};
%!error <property 'En' of class 'class_val_bug64739': 'Nope' is invalid; value must be 'High', 'Medium', or 'Low'>
%! o = class_val_bug64739 ();
%! o.En = 'Nope';
%!error <property 'En' of class 'class_val_bug64739': value must be 'High', 'Medium', or 'Low'>
%! o = class_val_bug64739 ();
%! o.En = 1;
%!error <property 'Ob' of class 'class_val_bug64739': value must be of type base_bug64739 or be convertible to base_bug64739>
%! o = class_val_bug64739 ();
%! o.Ob = 5;

## The value is given the declared size: a scalar fills it, a vector takes
## its orientation, and [] is empty in the free dimensions.
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.S = int8 (5);
%! assert (o.S, 5);
%! o.R = 7;
%! assert (o.R, [7, 7, 7]);
%! o.R = [1; 2; 3];
%! assert (o.R, [1, 2, 3]);
%! o.R = ones (1, 1, 3);
%! assert (o.R, [1, 1, 1]);
%! o.R(2) = 5;
%! assert (o.R, [1, 5, 1]);
%! o.RC = [1; 2];
%! assert (o.RC, [1, 2]);
%! o.RC = [];
%! assert (o.RC, zeros (1, 0));
%! o.RC = 5;
%! assert (o.RC, 5);
%! o.C = [1, 2, 3];
%! assert (o.C, [1; 2; 3]);
%! o.C = [];
%! assert (o.C, zeros (0, 1));
%! o.M = 5;
%! assert (o.M, [5, 5; 5, 5]);
%! o.P = 5;
%! assert (o.P, [5; 5]);
%! o.P = [];
%! assert (o.P, zeros (2, 0));
%! o.D = ones (2, 2, 2);
%! assert (size (o.D), [2, 2, 2]);
%!error <property 'S' of class 'class_val_bug64739': value must be a scalar>
%! o = class_val_bug64739 ();
%! o.S = [];
%!error <property 'S' of class 'class_val_bug64739': value must be a scalar>
%! o = class_val_bug64739 ();
%! o.S = [1, 2];
%!error <property 'R' of class 'class_val_bug64739': value must be a vector with 3 elements>
%! o = class_val_bug64739 ();
%! o.R = [1, 2];
%!error <property 'R' of class 'class_val_bug64739': value must be a vector with 3 elements>
%! o = class_val_bug64739 ();
%! o.R(4) = 1;
%!error <property 'R' of class 'class_val_bug64739': value must be a vector with 3 elements>
%! o = class_val_bug64739 ();
%! o.R(2) = [];
%!error <property 'RC' of class 'class_val_bug64739': value must be a vector>
%! o = class_val_bug64739 ();
%! o.RC = [1, 2; 3, 4];
%!error <property 'M' of class 'class_val_bug64739': value must be a matrix of size 2-by-2>
%! o = class_val_bug64739 ();
%! o.M = [1, 2, 3, 4];
%!error <property 'M' of class 'class_val_bug64739': value must be a matrix of size 2-by-2>
%! o = class_val_bug64739 ();
%! o.M(3, 3) = 1;
%!error <property 'P' of class 'class_val_bug64739': value must be a matrix with 2 rows>
%! o = class_val_bug64739 ();
%! o.P = [1, 2, 3];

## Validation functions run last, in order; the name of the property stands
## for the value, and a local function of the class file may be one.
%!test <*64739>
%! o = class_val_bug64739 ();
%! o.Gt = 5;
%! assert (o.Gt, 5);
%! o.Lab = 'Medium';
%! assert (o.Lab, 'Medium');
%! o.Lc = 2;
%! assert (o.Lc, 2);
%!error <property 'Ord' of class 'class_val_bug64739': value must be a scalar>
%! o = class_val_bug64739 ();
%! o.Ord = [-1, -2];
%!error <property 'Ord' of class 'class_val_bug64739': Ord must be positive; found 1 elements that were not: values -1>
%! o = class_val_bug64739 ();
%! o.Ord = -1;
%!error <property 'Two' of class 'class_val_bug64739': Two must be integer-valued; but it had fractional values in some elements>
%! o = class_val_bug64739 ();
%! o.Two = -1.5;
%!error <property 'Gt' of class 'class_val_bug64739': Gt must be greater than 2.000000; found 1 elements that were not: values 1>
%! o = class_val_bug64739 ();
%! o.Gt = 1;
%!error <property 'Lab' of class 'class_val_bug64739': Lab must be one of the specified valid values; found 1 elements that were not>
%! o = class_val_bug64739 ();
%! o.Lab(1) = 'X';
%!error <property 'Lc' of class 'class_val_bug64739': local_check_bug64739: negative value>
%! o = class_val_bug64739 ();
%! o.Lc = -1;

## A set method receives the validated value, and its own assignment is not
## validated; an assignment to another property is.
%!test <*64739>
%! o = class_set_bug64739 ();
%! o.v = int8 (5);
%! assert ({o.got, o.v}, {"double", 5});
%! o.w = 5;
%! assert (o.w, [5, 5]);
%!error <property 'v' of class 'class_set_bug64739': value must be a scalar>
%! o = class_set_bug64739 ();
%! o.v = [1, 2];
%!error <property 'x' of class 'class_set_bug64739': value must be a scalar>
%! o = class_set_bug64739 ();
%! o.y = 5;

## A dependent property is validated when set, not when got.
%!test <*64739>
%! o = class_dep_bug64739 ();
%! o.d = int8 (5);
%! assert ({o.got, o.d}, {"double", [1, 2, 3]});
%!error <property 'd' of class 'class_dep_bug64739': value must be a scalar>
%! o = class_dep_bug64739 ();
%! o.d = [1, 2];

## The constructor's assignments are validated.
%!assert <*64739> (class_ctor_bug64739 (5).p, 5)
%!error <property 'p' of class 'class_ctor_bug64739': value must be a scalar>
%! class_ctor_bug64739 ([1, 2]);

## A failed assignment leaves a handle object unchanged.
%!test <*64739>
%! h = class_handle_bug64739 ();
%! try
%!   h.R(4) = 1;
%! end_try_catch
%! assert (h.R, [1, 2, 3]);
%! h.R = [4; 5; 6];
%! assert (h.R, [4, 5, 6]);

## A size with no elements is an empty array of the class: the constructor
## is not called, so a class may hold an array of itself.
%!test <*64739>
%! t = class_tree_bug64739 ();
%! assert ({class(t.children), size(t.children)},
%!         {"class_tree_bug64739", [1, 0]});
%! o = class_empty_bug64739 ();
%! assert ({size(o.n), size(o.a), size(o.c)}, {[1, 0], [1, 0], [0, 1]});
%!error <implicit default value of property 'p' of class 'class_self_bug64739': the default value needs an object of the class itself>
%! class_self_bug64739 ();
%!error <implicit default value of property 'a' of class 'class_habs_bug64739': cannot instantiate object for abstract class 'abstract_bug64739'>
%! class_habs_bug64739 ();

## A size declared with values other than nonnegative integers, with values
## too large for Octave's index type, or with one dimension.
%!error <property 'p' of class 'class_badsize_bug64739': a size must be given by nonnegative integers or ':'>
%! class_badsize_bug64739 ();
%!error <property 'p' of class 'class_bigsize_bug64739': a size is too large for Octave's index type>
%! class_bigsize_bug64739 ();
%!error <property 'p' of class 'class_infsize_bug64739': a size is too large for Octave's index type>
%! class_infsize_bug64739 ();
%!error <property 'p' of class 'class_onedim_bug64739': a size must have at least two dimensions>
%! class_onedim_bug64739 ();

## A converter method of the value's class, the value of a member of an
## enumeration class derived from a built-in class, and the constructor of
## a classdef class convert; a class without a constructor takes no value.
%!test <*64739>
%! o = class_conv_bug64739 ();
%! o.D = dconv_bug64739 ();
%! assert (o.D, 42);
%! o.Ch = dconv_bug64739 ();
%! assert (o.Ch, "conv");
%! o.L = dconv_bug64739 ();
%! assert (o.L, true);
%! o.D = ienum_bug64739.High;
%! assert (o.D, 10);
%! o.W = 5;
%! assert ({class(o.W), o.W.v}, {"wrap_bug64739", 5});
%!error <property 'B' of class 'class_conv_bug64739': value must be of type base_bug64739 or be convertible to base_bug64739>
%! o = class_conv_bug64739 ();
%! o.B = 5;

## Arrays of enumeration members from values and from names.
%!test <*64739>
%! o = class_conv_bug64739 ();
%! o.E = [1, 10];
%! assert (o.E == [ienum_bug64739.Low, ienum_bug64739.High], [true, true]);
%! o.E2 = {"High", "low"};
%! assert (o.E2 == [enum_bug64739.High, enum_bug64739.Low], [true, true]);
%!error <property 'E2' of class 'class_conv_bug64739': 'Nope' is invalid; value must be 'High', 'Medium', or 'Low'>
%! o = class_conv_bug64739 ();
%! o.E2 = {"High", "Nope"};
%!error <property 'E' of class 'class_conv_bug64739': value must be 'Low' or 'High'>
%! o = class_conv_bug64739 ();
%! o.E = [1, 5];

## A vector lies along the one dimension of a size that is not 1; a scalar
## into a size with no elements is empty.
%!test <*64739>
%! o = class_conv_bug64739 ();
%! o.N3 = [1, 2, 3];
%! assert (size (o.N3), [1, 1, 3]);
%! o.Q = 5;
%! assert (o.Q, [5, 5, 5]);
%! o.Z = 5;
%! assert (size (o.Z), [1, 0]);
%!error <property 'Q' of class 'class_conv_bug64739': value must be a matrix with 3 columns>
%! o = class_conv_bug64739 ();
%! o.Q = [1; 2; 3];

## A validator named in a namespace, a private function of the class folder,
## and a validator's own identifier.
%!test <*64739>
%! o = class_nsval_bug64739 ();
%! o.p = 2;
%! assert (o.p, 2);
%! o = class_pval_bug64739 ();
%! o.p = 2;
%! assert (o.p, 2);
%!error <property 'p' of class 'class_nsval_bug64739': check_bug64739: negative value>
%! o = class_nsval_bug64739 ();
%! o.p = -1;
%!error <property 'p' of class 'class_pval_bug64739': pcheck_bug64739: negative value>
%! o = class_pval_bug64739 ();
%! o.p = -1;

## A property that implements an abstract one keeps its validation, which
## names the abstract class.
%!test <*64739>
%! o = asub_bug64739 ();
%! o.a = 4;
%! assert (o.a, 4);
%!error <property 'a' of class 'abase_bug64739': value must be a scalar>
%! o = asub_bug64739 ();
%! o.a = [1, 2, 3];
%!error <^default value of property 'a' of class 'abase_bug64739': a must be positive; found 1 elements that were not: values -1>
%! asubbad_bug64739 ();

## A constant property is converted too.
%!assert <*64739> (class_constok_bug64739.J, int8 (127))

## An element of an object array is validated as a scalar object is.
%!test <*64739>
%! o = [class_val_bug64739(), class_val_bug64739()];
%! o(2).S = 3;
%! assert ([o.S], [0, 3]);
%!error <property 'S' of class 'class_val_bug64739': value must be a scalar>
%! o = [class_val_bug64739(), class_val_bug64739()];
%! o(2).S = [1, 2];

## Each kind of failure has its own identifier; a validator's own identifier
## is kept.
%!error id=Octave:property-validation:class
%! o = class_val_bug64739 ();
%! o.D = {1};
%!error id=Octave:property-validation:size
%! o = class_val_bug64739 ();
%! o.S = [1, 2];
%!error id=Octave:property-validation:size
%! class_onedim_bug64739 ();
%!error id=Octave:property-validation:validator
%! o = class_val_bug64739 ();
%! o.Ord = -1;
%!error id=Octave:property-validation:default
%! class_fh11_bug64739 ();
%!error id=Octave:property-validation:default
%! class_habs_bug64739 ();
%!error id=pcheck_bug64739:negative
%! o = class_pval_bug64739 ();
%! o.p = -1;

## A loaded value that the class no longer accepts is replaced by the default
## value, with a warning; others are converted as when assigned.  An object
## is saved under a first definition of its class, then loaded under a second
## one with declared validation.
%!function d = save_old_bug64739 ()
%!  d = tempname ();
%!  v1 = fullfile (d, "v1");
%!  v2 = fullfile (d, "v2");
%!  mkdir (v1);
%!  mkdir (v2);
%!  fid = fopen (fullfile (v1, "load_bug64739.m"), "w");
%!  fprintf (fid, "classdef load_bug64739\n  properties\n    p = 1;\n");
%!  fprintf (fid, "    q = 1;\n    r = 1;\n    s = 1;\n    t = 1;\n");
%!  fprintf (fid, "  endproperties\nendclassdef\n");
%!  fclose (fid);
%!  fid = fopen (fullfile (v2, "load_bug64739.m"), "w");
%!  fprintf (fid, "classdef load_bug64739\n  properties\n");
%!  fprintf (fid, "    p (1,1) double = 7;\n    q {mustBePositive} = 8;\n");
%!  fprintf (fid, "    r double = 9;\n    s int8 = 10;\n");
%!  fprintf (fid, "    t (:,1) double = 11;\n  endproperties\nendclassdef\n");
%!  fclose (fid);
%!  addpath (v1);
%!  unwind_protect
%!    obj = load_bug64739 ();
%!    obj.p = [1, 2, 3];
%!    obj.q = -5;
%!    obj.r = "abc";
%!    obj.s = 300;
%!    obj.t = [1, 2];
%!    save (fullfile (d, "obj.mat"), "obj");
%!  unwind_protect_cleanup
%!    rmpath (v1);
%!  end_unwind_protect
%!endfunction
%!function clear_classes_bug64739 ()
%!  clear -classes;
%!endfunction

## This test clears the classes, and the functions defined above with them,
## so it comes last.
%!test <*64739>
%! d = save_old_bug64739 ();
%! v2 = fullfile (d, "v2");
%! unwind_protect
%!   clear_classes_bug64739 ();
%!   addpath (v2);
%!   warning ("on", "Octave:property-validation:load", "local");
%!   warning ("on", "quiet", "local");
%!   lastwarn ("");
%!   x = load (fullfile (d, "obj.mat"));
%!   [msg, id] = lastwarn ();
%!   o = x.obj;
%!   assert ({o.p, o.q, o.r, o.s, o.t},
%!           {7, 8, [97, 98, 99], int8(127), [1; 2]});
%!   assert ({id, msg},
%!           {"Octave:property-validation:load", ...
%!            "load: property 'q' of class 'load_bug64739': q must be positive; found 1 elements that were not: values -5; using the default value"});
%! unwind_protect_cleanup
%!   rmpath (v2);
%!   confirm_recursive_rmdir (false, "local");
%!   rmdir (d, "s");
%! end_unwind_protect
