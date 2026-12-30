########################################################################
##
## Copyright (C) 2013-2026 The Octave Project Developers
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

%%  Test script for classdef OOP.
%%  Requires the path to contain the test classes.
%%
%%  Note: This script and all classes are also intended to run
%%        in MATLAB to test compatibility.  Don't break that!
%%
%%  FIXME: This script tests to ensure that things done correctly work
%%         correctly.  It should also check that things done incorrectly
%%         error properly.
%%
%%  The classes used for the tests reside in the test/classdef with others
%%  in the test directory.
%%
%%  The classes provide the ability to test most of the major features
%%  of the classdef OOP facilities.  There are a number of classes, mostly
%%  kind of the same, that create a hierarchy.

%%  Basic classdef tests for value class
%!shared p, q, i, amt
%! q = foo_value_class ();
%! p = foo_value_class (4, 4*12, 50e3);
%! i = p.rate / (12 * 100);
%! amt = (p.principle * i) / (1 - (1 + i)^(-p.term));
%!assert (isempty (q.rate))
%!assert (isempty (q.principle))
%!assert (isempty (q.term))
%!assert (strcmp (class (p), 'foo_value_class'))
%!assert (p.term == 48)
%!assert (p.rate == 4.0)
%!assert (p.principle == 50e3)
%!assert (p.amount, amt, eps ())
%!assert (amount (p), amt, eps ())
%!test <55961>
%! assert (properties (p), {'rate'; 'term'; 'principle'});
%!test <*55858>
%! assert (methods (p), {'amount'; 'foo_value_class'});
%!assert (isempty (foo_value_class().rate))
%!error <property 'rate' is not constant> foo_value_class.rate
%!shared  # clear all shared variables for remainder of tests

%%  Static method and Constant Property
%!assert (foo_static_method_constant_property.radians_per_cycle == 2*pi)
%!assert (foo_static_method_constant_property().radians_per_cycle == 2*pi)
%!assert (foo_static_method_constant_property().pie == pi)
%!error <property 'frequency' is not constant> foo_static_method_constant_property.frequency
%!error <method 'cosine' is not static> foo_static_method_constant_property.cosine
%!test
%! obj = foo_static_method_constant_property;
%! obj.frequency = 10;
%! assert (obj.cosine (0.1), cos (2 * pi * 10 * 0.1), eps ());
%! assert (obj.sine (0.1), sin (2 * pi * 10 * 0.1), eps ());

%!test
%! obj = foo_method_changes_property_size (3);
%! obj = obj.move_element_to_end (2);
%! assert (isequal (obj.element, [1 3 2]));

%!error <syntax error> plist_t1
%!assert (strcmp (class (plist_t2), 'plist_t2'))
%!assert (strcmp (class (plist_t3), 'plist_t3'))

%!test
%! obj = struct_wrapper ();
%! obj{'a'} = 1;
%! assert (obj{'a'} == 1);
%! obj{'bc'} = 2;
%! assert (obj{'bc'} == 2);
%! assert (isequal (obj{'a', 'bc'}, [1 2]));

%% Test for meta.class.fromName
%!test <*51935>
%! mc = meta.class.fromName ('inputParser');
%! assert (mc.Name, 'inputParser');

%!test <*51935>
%! mc = meta.class.fromName ('containers.Map');
%! assert (mc.Name, 'containers.Map');

%% Do not change this to "containers.Map()".  This test is intended to
%% ensure that calling a function in a +package directory will work
%% properly.
%!test <*51715>
%! x = containers.Map;
%! assert (isobject (x));

%!test <*52096>
%! cls = meta.class.fromName ("__nonexi$tent_cl@$$__");
%! assert (class (cls), "meta.class");
%! assert (size (cls), [0, 0]);

%!test <*52096>
%! pkg = meta.package.fromName ("__nonexi$tent_p@ck@ge__");
%! assert (class (pkg), "meta.package");
%! assert (size (pkg), [0, 0]);

%% Test overloaded subsref and subsasgn functions.
%% (bug #54783, bug #54966, and bug #55223)
%!test <*54783>
%! obj = foo_subsref_subsasgn (1);
%! obj(2) = 3;
%! assert (obj(2) == 3);
%! assert (obj{2} == 3);
%! assert (isequal (obj.x, [1 3 3 4]));
%! obj{2} = 4;
%! assert (obj(2) == 4);
%! assert (obj{2} == 4);
%! assert (isequal (obj.x, [1 4 3 4]));
%! obj(end) = 6;
%! assert (obj(end) == 6);
%! assert (obj{end} == 6);
%! assert (isequal (obj.x, [1 4 3 6]));
%! obj{end} = 8;
%! assert (obj(end) == 8);
%! assert (obj{end} == 8);
%! assert (isequal (obj.x, [1 4 3 8]));
%! obj.x = 1:4;
%! assert (isequal (obj.x, 1:4));
%! obj(1:3) = 7:9;
%! assert (isequal (obj(1:3), 7:9));
%! assert (isequal (obj.x, [7 8 9 4]));
%! obj(2:end) = 5:7;
%! assert (isequal (obj(2:end), 5:7));
%! assert (isequal (obj.x, [7 5 6 7]));

%!test <*54966>
%! obj = foo_subsref_subsasgn (1);
%! obj{1:3} = 5:7;
%! assert (isequal ([obj{1:3}], 5:7));
%! assert (isequal (obj.x, [5 6 7 4]));
%! obj{2:end} = 7:9;
%! assert (isequal ([obj{2:end}], 7:9));
%! assert (isequal (obj.x, [5 7 8 9]));
%! fail ("[obj{1:3}] = 5:7;", "invalid number of output arguments");

%!test <*54783>
%! obj = foo_subsref_subsasgn (1);
%! obj.x(2) = 3;
%! assert (obj.x(2) == 3);
%! assert (obj.x{2} == 3);
%! assert (isequal (obj.x, [1 3 3 4]));
%! obj.x{2} = 4;
%! assert (obj.x(2) == 4);
%! assert (obj.x{2} == 4);
%! assert (isequal (obj.x, [1 4 3 4]));
%! obj.x(end) = 6;
%! assert (obj.x(end) == 6);
%! assert (obj.x{end} == 6);
%! assert (isequal (obj.x, [1 4 3 6]));
%! obj.x{end} = 8;
%! assert (obj.x(end) == 8);
%! assert (obj.x{end} == 8);
%! assert (isequal (obj.x, [1 4 3 8]));
%! obj.x = 1:4;
%! assert (isequal (obj.x, 1:4));
%! obj.x(1:3) = 7:9;
%! assert (isequal (obj.x(1:3), 7:9));
%! assert (isequal (obj.x, [7 8 9 4]));
%! obj.x(2:end) = 5:7;
%! assert (isequal (obj.x(2:end), 5:7));
%! assert (isequal (obj.x, [7 5 6 7]));

%!test <*54966>
%! obj = foo_subsref_subsasgn (1);
%! obj.x{1:3} = 5:7;
%! assert (isequal ([obj.x{1:3}], 5:7));
%! assert (isequal (obj.x, [5 6 7 4]));
%! obj.x{2:end} = 7:9;
%! assert (isequal ([obj.x{2:end}], 7:9));
%! assert (isequal (obj.x, [5 7 8 9]));
%! fail ("[obj.x{1:3}] = 5:7;", "invalid number of output arguments");

%!test <*60723>
%! # Check that numel is not called in subsasgn, simple assignment
%! obj = class_bug60723A;
%! obj.c = 20;
%! assert (obj.c, 20);

%!test <60723>
%! # Check that numel is not called in subsasgn, multi-assignment
%! obj = class_bug60723A ();
%! [obj.c] = 20;
%! assert (obj.c, 20);

%!test <60723>
%! # Check that numel is not called in subsref
%! obj = class_bug60723B ();
%! assert ([obj{1:5}], repelem (5, 5));
%! assert ([obj(1:5).a], repelem (5, 5));

%!test <*60723>
%! obj = class_bug60723C ();
%! assert ([obj{1:end}], repelem (4, 4));
%! [a, b] = obj.x{1:end};

%!test <*55223>
%! obj = foo_subsref_subsasgn (2);
%! obj{2}(2) = 3;
%! assert (obj{2}(2) == 3);
%! obj{2}{2} = 4;
%! assert (obj{2}{2} == 4);

%!test <*54966>
%! obj = foo_subsref_subsasgn (2);
%! obj{1:2}(1:2) = ones (2);
%! assert (isequal (obj{1:2}(1:2), ones (2)));
%! obj{3:4}(3:4) = 4 * ones (2);
%! assert (isequal (obj{3:4}(3:4), 4 * ones (2)));

%!test <*52614>
%! A = class_bug52614A ();
%! assert (A.a, 1);
%! B = class_bug52614B ();
%! assert (B.a, 1);
%! assert (B.b, 2);

%!test <*55766>
%! x = class_bug55766 ();
%! props = {"testprop"; "publictestprop"; "notahiddentestprop"};
%! assert (properties (x), props);

%!test <*60763>
%! x = bug_60763 ();
%! assert (x.foobar (), {"some_property"});
%! assert (x.methods (), 42);

## Multi-output constructor tests (bug #67845).

## two-output constructor, no input args
%!test <*67845>
%! [obj, val] = class_bug67845A ();
%! assert (isa (obj, "class_bug67845A"));
%! assert (val, 0);

## previous test, but with handle classes
%!test <*67845>
%! [obj, val] = class_bug67845A_handle ();
%! assert (isa (obj, "class_bug67845A_handle"));
%! assert (val, 0);
%! obj2 = obj;
%! assert (obj2.prop, 0);

## two-output constructor with input args
%!test <*67845>
%! [obj, val] = class_bug67845A (5);
%! assert (isa (obj, "class_bug67845A"));
%! assert (val, 5);

## previous test, but with handle classes
%!test <*67845>
%! [obj, val] = class_bug67845A_handle (5);
%! assert (isa (obj, "class_bug67845A_handle"));
%! assert (val, 5);
%! obj2 = obj;
%! obj.prop = 10;
%! assert (obj2.prop, 10);

## single-output call to two-output-declared constructor
%!test <*67845>
%! obj = class_bug67845A ();
%! assert (isa (obj, "class_bug67845A"));
%! assert (obj.prop, 0);

## previous test, but with handle classes
%!test <*67845>
%! obj = class_bug67845A_handle ();
%! assert (isa (obj, "class_bug67845A_handle"));
%! assert (obj.prop, 0);

## double-output with implicit superclass constructor
%!test <*67845>
%! [obj, val] = class_bug67845B ();
%! assert (isa (obj, "class_bug67845B"));
%! assert (isa (obj, "class_bug67845A"));
%! assert (obj.prop, 0);

## previous test, but with handle classes
%!test <*67845>
%! [obj, status] = class_bug67845B_handle ();
%! assert (isa (obj, "class_bug67845B_handle"));
%! assert (isa (obj, "class_bug67845B_handle"));
%! assert (obj.prop, 0);

## quad-output constructor with zero input args
%!test <*67845>
%! [obj, val1, val2, val3, val4] = class_bug67845C ();
%! assert (isa (obj, 'class_bug67845C'));
%! assert (val1, 1);
%! assert (val2, 2);
%! assert (val3, 3);
%! assert (val4, 4);

## previous test, but with handle classes
%!test <*67845>
%! [obj, val1, val2, val3, val4] = class_bug67845C_handle ();
%! assert (isa (obj, 'class_bug67845C_handle'));
%! assert (val1, 1);
%! assert (val2, 2);
%! assert (val3, 3);
%! assert (val4, 4);

## quad-output constructor with two input args
%!test <*67845>
%! [obj, val1, val2, val3, val4] = class_bug67845C ('5', {3});
%! assert (isa (obj, 'class_bug67845C'));
%! assert (val1, '5');
%! assert (val2, {3});
%! assert (val3, 3);
%! assert (val4, 4);

## previous test, but with handle classes
%!test <*67845>
%! [obj, val1, val2, val3, val4] = class_bug67845C_handle ('5', {3});
%! assert (isa (obj, 'class_bug67845C_handle'));
%! assert (val1, '5');
%! assert (val2, {3});
%! assert (val3, 3);
%! assert (val4, 4);

## quad-output constructor with four input args
%!test <*67845>
%! ## Have to declare func handle separately to check equality
%! f = @(x) x + 1;
%! [obj, val1, val2, val3, val4] = ...
%!   class_bug67845C ('5', [10, 11; 12, 13], {15}, f);
%! assert (isa (obj, 'class_bug67845C'));
%! assert (val1, '5');
%! assert (val2, [10, 11; 12, 13]);
%! assert (val3, {15});
%! assert (val4, f);

## previous test, but with handle classes
%!test <*67845>
%! ## Have to declare func handle separately to check equality
%! f = @(x) x + 1;
%! [obj, val1, val2, val3, val4] = ...
%!   class_bug67845C_handle ('5', [10, 11; 12, 13], {15}, f);
%! assert (isa (obj, 'class_bug67845C_handle'));
%! assert (val1, '5');
%! assert (val2, [10, 11; 12, 13]);
%! assert (val3, {15});
%! assert (val4, f);

## test class with methods in @folder and in classdef definition
%!assert <*62802> (numel (methods ("class_bug62802")), 4)

## Test class with duplicate definitions for methods (A) and properties (B)
## This is bug #66930.
## Also bug #60489 (duplicate)
%!error <duplicate method>   A = class_bug66930A ([1 2 3], 3);
%!error <duplicate property> B = class_bug66930B ([1 2 3], 3);

## break closure cycles for classdef arrays
%!test <*67749>
%! fcn = cdef_array_break_cycles ();
%! result = fcn ([]);
%! assert (numel (result), 2);
%! assert (class (result), "foo_value_class");

## duplicate definitions of methods in parent classes (bug #50011)
%!error <method .*: conflicting definitions>
%! cls_50011 = class_bug50011_1 ();
%! cls_50011.m_c ();

## duplicate definitions of properties in parent classes (bug #50011)
%!error <property .* conflicting>
%! cls_50011 = class_bug50011_2 ();
%! cls_50011.m_c ();

## A multiple assignment to the elements of a struct or cell array held in a
## property of an object assigns one value to each element
%!test <*65135>
%! obj = value_class ();
%! obj.a(1).b = 1;
%! obj.a(2).b = 1;
%! x = {1, 2};
%! [obj.a.b] = x{:};
%! assert ([obj.a.b], [1, 2]);
%!test <*65135>
%! obj = handle_class ();
%! obj.a(1).b = 1;
%! obj.a(2).b = 1;
%! [obj.a.b] = deal (5, 6);
%! assert ([obj.a.b], [5, 6]);
%!test <*65135>
%! obj = value_class ();
%! obj.a(1).b = 1;
%! obj.a(2).b = 1;
%! [obj.a.b] = deal (5);
%! assert ([obj.a.b], [5, 5]);
%!test <*65135>
%! obj = value_class ();
%! obj.a(1).b = 1;
%! obj.a(2).b = 1;
%! x = {1, 2, 3};
%! [obj.a.b] = x{:};
%! assert ([obj.a.b], [1, 2]);
%!test <*65135>
%! obj = value_class ();
%! obj.a(1).b = 1;
%! obj.a(2).b = 1;
%! [obj.a(:).b] = deal (7, 8);
%! assert ([obj.a.b], [7, 8]);
%!test <*65135>
%! obj = value_class ();
%! obj.a = {1, 2};
%! [obj.a{:}] = deal (3, 4);
%! assert (obj.a, {3, 4});
%!test <*65135>
%! obj = value_class ();
%! obj.a(1).s.b = 1;
%! obj.a(2).s.b = 1;
%! [obj.a.s] = deal (struct ("b", 3), struct ("b", 4));
%! assert ([obj.a(1).s.b, obj.a(2).s.b], [3, 4]);

## sizeof tests (bug #55810)

## sizeof a value classdef with no values inside properties
%!test <*55810>
%! obj = value_class ();
%! assert (sizeof (obj), 0);

## previous test, but with a classdef array
%!test <*55810>
%! obj(2, 2) = value_class ();
%! assert (sizeof (obj), 0);

## sizeof a value classdef with clearly defined value sizes inside properties
%!test <*55810>
%! obj = value_class ();
%! obj.a = uint8 (1);
%! obj.b = uint16 (1);
%! obj.c = uint32 (1);
%! obj.d = uint64 (1);
%! true_size = sum ([sizeof(obj.a), sizeof(obj.b), ...
%!   sizeof(obj.c), sizeof(obj.d)]);
%! assert (sizeof (obj), true_size);

## previous test, but with a classdef array
%!test <*55810>
%! obj(2, 2) = value_class ();
%! for i = 1:numel (obj)
%!   obj(i).a = uint8 (1);
%!   obj(i).b = uint16 (1);
%!   obj(i).c = uint32 (1);
%!   obj(i).d = uint64 (1);
%! endfor
%! true_size = sum ([sizeof([obj.a]), sizeof([obj.b]), ...
%!   sizeof([obj.c]), sizeof([obj.d])]);
%! assert (sizeof (obj), true_size);

## sizeof a value classdef that contains a classdef
%!test <*55810>
%! obj = value_class ();
%! obj_inner = value_class ();
%! obj_inner.a = uint8 (1);
%! obj_inner.b = uint16 (1);
%! obj_inner.c = uint32 (1);
%! obj_inner.d = uint64 (1);
%! obj.a = obj_inner;
%! true_size = sum ([sizeof(obj.a), sizeof(obj.b), ...
%!   sizeof(obj.c), sizeof(obj.d)]);
%! assert (sizeof (obj), true_size);

## previous test, but with a classdef array
%!test <*55810>
%! obj(2, 2) = value_class ();
%! obj_inner = value_class ();
%! obj_inner.a = uint8 (1);
%! obj_inner.b = uint16 (1);
%! obj_inner.c = uint32 (1);
%! obj_inner.d = uint64 (1);
%! for i = 1:numel (obj)
%!   obj(i).a = obj_inner;
%! endfor
%! true_size = sum ([sizeof([obj.a]), sizeof([obj.b]), ...
%!   sizeof([obj.c]), sizeof([obj.d])]);
%! assert (sizeof (obj), true_size);

## sizeof a value classdef that is a subclass of another
%!test <*55810>
%! obj = value_class_subclass ();
%! obj.a = uint8 (1);
%! obj.b = uint16 (1);
%! obj.c = uint32 (1);
%! obj.d = uint64 (1);
%! true_size = sum ([sizeof(obj.a), sizeof(obj.b), ...
%!   sizeof(obj.c), sizeof(obj.d)]);
%! assert (sizeof (obj), true_size);
%! obj.z = uint64 (1);
%! true_size = true_size + sizeof (obj.z);
%! assert (sizeof (obj), true_size);

## overloaded sizeof method
%!test <*55810>
%! obj = overloaded_sizeof_class ();
%! assert (sizeof (obj), -5);  # the retval of the overloaded method
%! obj.a = uint8 (1);
%! assert (sizeof (obj), -5);
%! assert (builtin ('sizeof', obj), 1);

## sizeof a handle class
%!test <*55810>
%! obj = handle_class ();
%! [computer, maxsize] = computer ();
%! if (maxsize == 2^(63))  # if machine is 64-bit:
%!   assert (sizeof (obj), 8);  # size is the machine word
%! endif

## reshape array of value class objects
%!test <*65179>
%! obj(1,1) = value_class ();
%! obj(2,3) = value_class ();
%! assert (size (obj), [2, 3]);
%! assert (size (reshape (obj, [3, 2])), [3, 2]);

## reshape array of handle class objects
%!test <*65179>
%! obj1(1,1) = handle_class ();
%! obj1(2,3) = handle_class ();
%! assert (size (obj1), [2, 3]);
%! obj2 = reshape (obj1, [3, 2]);
%! assert (size (obj2), [3, 2]);
%! obj1(2,3).a = 42;
%! assert (obj2(3,2).a, 42);

## reshape array of value class objects with overloaded reshape function
%!test <*65179>
%! obj1(1,1) = value_class_reshape ();
%! obj1(2,3) = value_class_reshape ();
%! assert (size (obj1), [2, 3]);
%! obj2 = reshape (obj1, [3, 2]);
%! assert (size (obj2), [2, 3]);
%! assert (obj2(end).a, [3, 2]);

## reshape on scalar objects only works for all-one dimensions
%!test <*65179>
%! assert (size (reshape (value_class (), [1, 1])), [1, 1]);

%!error <cannot reshape scalar .* to .* array>
%! reshape (value_class (), [3, 2]);

## subsasgn of classdef array with fewer ()-indices than array dimensions
%!test <*65179>
%! obj(2,3,2) = value_class ();
%! obj(12).a = 42;
%! assert (size (obj), [2, 3, 2]);
%! assert (obj(2,3,2).a, 42);
%! obj(2,4).a = 33;
%! assert (size (obj), [2, 3, 2]);
%! assert (obj(2,1,2).a, 33);

## properties take precedence over methods with the same name
%!test <*67362>
%! obj = class_bug67362 ();
%! assert (obj.shared_name, 42);

## concatenation of value classes without conversion
%!test <*44665>
%! p = class_pair (3, 5);
%! p2 = class_pair (7, 4);
%! y = [p, [p2, p]];
%! assert (size (y), [1, 3]);
%! assert ([y.first; y.second], [3, 7, 3; 5, 4, 5]);
%! z = [y; p2, [p2, p]];
%! assert (size (z), [2, 3]);
%! assert ([z.first; z.second], [3, 7, 7, 7, 3, 3; 5, 4, 4, 4, 5, 5]);
%! v = [z, z; y, p, [p2, p]];
%! assert (size (v), [3, 6]);

## concatenation of value classes using functions
%!test <*44665>
%! p = class_pair (3, 5);
%! p2 = class_pair (7, 4);
%! assert( size (horzcat (p, p2, p)), [1, 3]);
%! assert( size (vertcat (p, p2, p)), [3, 1]);
%! assert( size (cat (4, p, p2)), [1, 1, 1, 2]);

## concatenation with handle class
%!test <*44665>
%! h = handle_class ();
%! h.a = 1;
%! h2 = handle_class ();
%! h2.a = 2;
%! arr = [h, h2, h];
%! assert (size (arr), [1, 3]);
%! assert ([arr(:).a], [1, 2, 1]);
%! h(1).a = 3;
%! assert ([arr(:).a], [3, 2, 3]);

## error message when concatenating incompatible classdefs, no constructors
%!error <cat: cannot convert from type "handle_class" to type "value_class">
%! v = value_class ();
%! h = handle_class ();
%! [ v, h ];

## previous test, but try type converting value class to handle class
%!error <cat: cannot convert from type "value_class" to type "handle_class">
%! v = value_class ();
%! h = handle_class ();
%! [ h, v ];

## error message when concatenating classdef and builtin-type, no constructor
%!error <cat: cannot convert from type "double" to type "value_class">
%! v = value_class ();
%! [ v, 3 ];

## previous test, but try type converting value class to handle class
%!error <cat: cannot convert from type "double" to type "handle_class">
%! h = handle_class ();
%! [ h, 3 ];

## concatenation of empty object with value class
%!test <*44665>
%! v = value_class ();
%! arr = [ [] v [] ];
%! arr = [ [] arr [] ];
%! assert (size(arr), [1 1]);

## previous test, but with handle class
%!test <*44665>
%! h = handle_class ();
%! arr = [ [] h [] ];
%! arr = [ [] arr [] ];
%! assert (size(arr), [1 1]);

## error message when concatenating incompatible classdefs, failed constructor
## FIXME: May change this error in the future to indicate that the type
## conversion was tried explicitly during a concatenation.  Right now, this
## error is thrown in the function "attempt_type_conversion" in data.cc, which
## may not necessarily be called by only "cat".
%!error <foo_value_class constructor failed for class_pair_elem argument>
%! f = foo_value_class (4, 12, 20000);
%! p = class_pair_elem (5);
%! [ f, p ];

## classdef concatenation of value classes using conversion method of
## non-dominant class.
## Since neither class in this example has a defined dominance relation, the
## dominant class is the left-most class in the concatenation.
%!test <*44665>
%! y = [class_pair_elem(7), class_pair(3, 5)];
%! assert (class (y), 'class_pair_elem');
%! assert (size (y), [1, 2]);
%! assert ([y.value], [7, 3]);

## previous test, but with handle classes
%!test <*44665>
%! y = [class_pair_elem_handle(7), class_pair_handle(3, 5)];
%! assert (class (y), 'class_pair_elem_handle');
%! assert (size (y), [1, 2]);
%! assert ([y.value], [7, 3]);

## classdef concatenation using constructor of dominant class to convert other
## classdefs
%!test <*44665>
%! y = [class_pair(3, 5), class_pair_elem(7)];
%! assert (class (y), 'class_pair');
%! assert ([y.first; y.second], [3, 7; 5, 0]);

## pprevious test, but with handle classes
%!test <*44665>
%! y = [class_pair_handle(3, 5), class_pair_elem_handle(7)];
%! assert (class (y), 'class_pair_handle');
%! assert ([y.first; y.second], [3, 7; 5, 0]);

## classdef concatenation of value classes using constructor of dominant class
## to convert built-in types
%!test <*44665>
%! y = class_pair_elem (1);
%! y = [y, double(2)];
%! y = [y, single(3)];
%! y = [y, int8(4)];
%! y = [y, uint8(5)];
%! y = [y, int16(6)];
%! y = [y, uint16(7)];
%! y = [y, int32(8)];
%! y = [y, uint32(9)];
%! y = [y, 'a'];
%! y = [y, true];
%! ## Have to declare func handle separately to check equality
%! f = @(x) x + 1;
%! y = [y, f];
%! y = [y, struct("foo", 1)];
%! y = [y, {1, 2, 3}];
%! assert (class (y), 'class_pair_elem');
%! assert (size (y), [1, 14]);
%! assert (y(2).value, double (2));
%! assert (y(3).value, single (3));
%! assert (y(4).value, int8 (4));
%! assert (y(5).value, uint8 (5));
%! assert (y(6).value, int16 (6));
%! assert (y(7).value, uint16 (7));
%! assert (y(8).value, int32 (8));
%! assert (y(9).value, uint32 (9));
%! assert (y(10).value, 'a');
%! assert (y(11).value, true);
%! assert (y(12).value, f);
%! assert (y(13).value, struct ("foo", 1));
%! assert (y(14).value, {1, 2, 3});

## previous test, but with handle classes
%!test <*44665>
%! y = class_pair_elem_handle (1);
%! y = [y, double(2)];
%! y = [y, single(3)];
%! y = [y, int8(4)];
%! y = [y, uint8(5)];
%! y = [y, int16(6)];
%! y = [y, uint16(7)];
%! y = [y, int32(8)];
%! y = [y, uint32(9)];
%! y = [y, 'a'];
%! y = [y, true];
%! ## Have to declare func handle separately to check equality
%! f = @(x) x + 1;
%! y = [y, f];
%! y = [y, struct("foo", 1)];
%! y = [y, {1, 2, 3}];
%! assert (class (y), 'class_pair_elem_handle');
%! assert (size (y), [1, 14]);
%! assert (y(2).value, double (2));
%! assert (y(3).value, single (3));
%! assert (y(4).value, int8 (4));
%! assert (y(5).value, uint8 (5));
%! assert (y(6).value, int16 (6));
%! assert (y(7).value, uint16 (7));
%! assert (y(8).value, int32 (8));
%! assert (y(9).value, uint32 (9));
%! assert (y(10).value, 'a');
%! assert (y(11).value, true);
%! assert (y(12).value, f);
%! assert (y(13).value, struct ("foo", 1));
%! assert (y(14).value, {1, 2, 3});

## concatenation of value classdef (dominant arg) and old-style classes
%!test <*44665>
%! p = class_pair_elem (1);
%! o = osc (2);
%! arr = [ p, o ];
%! assert (class (arr), 'class_pair_elem');
%! assert (size (arr), [1 2]);

## concatenation of value classdef (dominant arg) and old-style classes
%!test <*44665>
%! p = class_pair_elem_handle (1);
%! o = osc (2);
%! arr = [ p, o ];
%! assert (class (arr), 'class_pair_elem_handle');
%! assert (size (arr), [1 2]);

## concatenation of old-style class (dominant arg) and value classdef
%!test <*44665>
%! p = class_pair_elem (1);
%! o = osc (2);
%! arr = [ o, p ];
%! assert (class (arr), 'osc');
%! assert (size (arr), [1 2]);

## concatenation of old-style class (dominant arg) and handle classdef
%!test <*44665>
%! p = class_pair_elem_handle (1);
%! o = osc (2);
%! arr = [ o, p ];
%! assert (class (arr), 'osc');
%! assert (size (arr), [1 2]);

## classdef array concatenation of value classes has value semantics
%!test <*44665>
%! p1 = class_pair_elem (1);
%! p2 = class_pair_elem (2);
%! arr = [p1, p2];
%! p1.value = 3;
%! ## Array elements should be independent copies (value semantics)
%! assert (arr(1).value, 1);
%! assert (arr(2).value, 2);
%! assert (p1.value, 3);

## classdef array concatenation of handle classes has handle semantics
%!test <*44665>
%! p1 = class_pair_elem_handle (1);
%! p2 = class_pair_elem_handle (2);
%! arr = [p1, p2];
%! p1.value = 3;
%! ## Array elements should be pointers to the same underlying object
%! assert (arr(1).value, 3);
%! assert (arr(2).value, 2);
%! assert (p1.value, 3);

## concatenation edge cases - single object operations
%!test <*44665>
%! p1 = class_pair (1, 2);
%! ## Concatenating single object should preserve dimensions
%! result = [p1];
%! assert (size (result), [1, 1]);
%! assert (result.first, 1);
%! ## Test assignment with a 1x1 object -- should work the same as a scalar
%! result.first = 2;
%! assert (result.first, 2);
%! ## Using cat with single object
%! result2 = cat (1, p1);
%! assert (size (result2), [1, 1]);
%! assert (result2.first, 1);

## previous test, but with handle classes
%!test <*44665>
%! h = class_pair_handle (1, 2);
%! ## Concatenating single object should preserve dimensions
%! result = [h];
%! assert (size (result), [1, 1]);
%! assert (result.first, 1);
%! ## Test assignment with a 1x1 object -- should work the same as a scalar
%! result.first = 2;
%! assert (result.first, 2);
%! ## Using cat with single object
%! result2 = cat (1, h);
%! assert (size (result2), [1, 1]);
%! assert (result2.first, 2);

## Concatenation with overloaded "cat" method, value class
%!test <*44665>
%! o1 = overloaded_cat_class ();
%! o1.data = 1;
%! o2 = overloaded_cat_class ();
%! o2.data = 2;
%! arr = horzcat(o1, o2);
%! # See "overloaded_cat_class.m" for specifics how cat is implemented
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2]);
%! arr = vertcat (arr, arr);
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2; 1, 2]);
%! arr = cat (3, arr, arr);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, cat (3, [1, 2; 1, 2], [1, 2; 1, 2]));

## previous test, but with handle classes
%!test <*44665>
%! o1 = overloaded_cat_class_handle ();
%! o1.data = 1;
%! o2 = overloaded_cat_class_handle ();
%! o2.data = 2;
%! arr = horzcat (o1, o2);
%! # See "overloaded_cat_class.m" for specifics how cat is implemented
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2]);
%! arr = vertcat (arr, arr);
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2; 1, 2]);
%! arr = cat (3, arr, arr);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, cat (3, [1, 2; 1, 2], [1, 2; 1, 2]));

## Test concatenation of classdef that overloads horzcat and vertcat, but not cat
## See "overloaded_horzcat_vertcat_class.m" for more specifics
%!test <*44665>
%! o1 = overloaded_horzcat_vertcat_class ();
%! o1.data = 1;
%! o2 = overloaded_horzcat_vertcat_class ();
%! o2.data = 2;
%! arr = horzcat(o1, o2);
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr = vertcat (o1, o2);
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1; 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr = [o1, o2; o1, o2];
%! assert (size (arr), [1, 1]);
%! assert (numel ({arr.data}), 1);
%! assert (arr.data, [1, 2; 1, 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr = cat (3, o1, o2);
%! assert (size (arr), [1, 1, 2]);
%! assert (numel ({arr.data}), 2);
%! assert (cat (3, arr.data), cat (3, 1, 2));

## previous test, but with handle classes
%!test <*44665>
%! o1 = overloaded_horzcat_vertcat_class_handle ();
%! o1.data = 1;
%! o2 = overloaded_horzcat_vertcat_class_handle ();
%! o2.data = 2;
%! arr_horzcat = horzcat (o1, o2);
%! assert (size (arr_horzcat), [1, 1]);
%! assert (numel ({arr_horzcat.data}), 1);
%! assert (arr_horzcat.data, [1, 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr_vertcat = vertcat (o1, o2);
%! assert (size (arr_vertcat), [1, 1]);
%! assert (numel ({arr_vertcat.data}), 1);
%! assert (arr_vertcat.data, [1; 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr_matrix = [o1, o2; o1, o2];
%! assert (size (arr_matrix), [1, 1]);
%! assert (numel ({arr_matrix.data}), 1);
%! assert (arr_matrix.data, [1, 2, 2; 1, 2, 2]);
%! o1.data = 1;
%! o2.data = 2;
%! arr = cat (3, o1, o2);
%! assert (size (arr), [1, 1, 2]);
%! assert (numel ({arr.data}), 2);
%! assert (cat (3, arr.data), cat (3, 1, 2));

## selection of dominant class when concatenating classdefs
## FIXME: This relies on the "InferiorClasses" attribute being supported.
%!test <44665>
%! p1 = class_pair_elem (1);
%! p2 = class_pair_elem_dominant (2);
%! arr = [ p1, p2 ];
%! assert (class (arr), 'class_pair_elem_dominant');

## previous test, but with handle classes
%!test <44665>
%! p1 = class_pair_elem_handle (1);
%! p2 = class_pair_elem_dominant_handle (2);
%! arr = [ p1, p2 ];
%! assert (class (arr), 'class_pair_elem_dominant_handle');

## deep copy (on write) of value class arrays
%!test <*54028>
%! arr1 = value_class ();
%! arr1.a = 1;
%! arr1(2) = arr1;
%! arr2 = arr1;
%! arr2(1).a = 2;
%! assert (arr1(1).a, 1);

## same thing with handle class arrays
%!test
%! arr1 = handle_class ();
%! arr1.a = 1;
%! arr1(2) = arr1;
%! arr2 = arr1;
%! arr2(1).a = 2;
%! assert (arr1(1).a, 2);

## Test classdef permutation

## scalar permute with value class - should return scalar unchanged
%!test <*65179>
%! obj = foo_value_class (4, 48, 50000);
%! result = permute (obj, [1, 2]);  # permute ignores out-of-bounds dims on scalars
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);

## previous test, but with handle classes
%!test <*65179>
%! obj = foo_handle_class (4, 48, 50000);
%! result = permute (obj, [1, 2]);  # permute ignores out-of-bounds dims on scalars
%! assert (isequal (obj.rate, result.rate));
%! obj.rate = 5;  # stress test handle semantics
%! assert (isequal (obj.rate, result.rate));
%! assert (isequal (obj.term, result.term));
%! assert (isequal (obj.principle, result.principle));

## scalar permute with value class and extra dim - should return scalar unchanged
%!test <*65179>
%! obj = foo_value_class (3, 36, 25000);
%! result = permute (obj, [2, 1, 3]);  # permute ignores extra ndims on scalars
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);

## previous test, but with handle classes
%!test <*65179>
%! obj = foo_handle_class (3, 36, 25000);
%! result = permute (obj, [2, 1, 3]);  # permute ignores extra ndims on scalars
%! assert (isequal (obj.rate, result.rate));
%! obj.rate = 4;  # stress test handle semantics
%! assert (isequal (obj.rate, result.rate));
%! assert (isequal (obj.term, result.term));
%! assert (isequal (obj.principle, result.principle));

## array permute - 2-D transpose
%!test <*65179>
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! obj4 = foo_value_class (6, 72, 10000);
%! arr = [obj1, obj2; obj3, obj4];
%! result = permute (arr, [2, 1]);
%! assert (size (result), [2, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);

## previous test, but with handle classes
%!test <*65179>
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! obj4 = foo_handle_class (6, 72, 10000);
%! arr = [obj1, obj2; obj3, obj4];
%! result = permute (arr, [2, 1]);
%! assert (size (result), [2, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);
%! arr(1,1).rate = 7;  # stress test handle semantics
%! assert (result(1,1).rate, arr(1,1).rate);

## 3-D array permute
%!test <*65179>
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! obj4 = foo_value_class (6, 72, 10000);
%! arr = cat (3, [obj1; obj2], [obj3; obj4]);  # 2x1x2 array
%! result = permute (arr, [2, 1, 3]);  # 1x2x2 array
%! assert (size (result), [1, 2, 2]);
%! assert (result(1,1,1).rate, arr(1,1,1).rate);
%! assert (result(1,2,1).rate, arr(2,1,1).rate);
%! assert (result(1,1,2).rate, arr(1,1,2).rate);
%! assert (result(1,2,2).rate, arr(2,1,2).rate);

## previous test, but with handle classes
%!test <*65179>
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! obj4 = foo_handle_class (6, 72, 10000);
%! arr = cat (3, [obj1; obj2], [obj3; obj4]);  # 2x1x2 array
%! result = permute (arr, [2, 1, 3]);  # 1x2x2 array
%! assert (size (result), [1, 2, 2]);
%! assert (result(1,1,1).rate, arr(1,1,1).rate);
%! assert (result(1,2,1).rate, arr(2,1,1).rate);
%! assert (result(1,1,2).rate, arr(1,1,2).rate);
%! assert (result(1,2,2).rate, arr(2,1,2).rate);
%! arr(1,1,1).rate = 7;  # stress test handle semantics
%! assert (result(1,1,1).rate, arr(1,1,1).rate);

## test overloaded "permute" method
## see "overloaded_permute_class.m" for more specifics
%!test <*65179>
%! obj1 = overloaded_permute_class;
%! obj2 = overloaded_permute_class;
%! obj3 = overloaded_permute_class;
%! obj4 = overloaded_permute_class;
%! arr = [obj1, obj2, obj3, obj4];
%! result = permute (arr, [2, 1]);
%! assert (size (result), [1, 4]);  # unchanged
%! result(1).data = 5;
%! assert (obj1.data, []);  # stress test value semantics
%! ## Make it into a 3-D array
%! arr = cat (3, arr, arr);
%! result = permute (arr, [1, 2, 3]);
%! assert (size (result), [2, 1, 4]);  # [1, 4, 2] -> [2, 1, 4]

## previous test, but with handle classes
%!test <*65179>
%! obj1 = overloaded_permute_class_handle;
%! obj2 = overloaded_permute_class_handle;
%! obj3 = overloaded_permute_class_handle;
%! obj4 = overloaded_permute_class_handle;
%! arr = [obj1, obj2, obj3, obj4];
%! result = permute (arr, [2, 1]);
%! assert (size (result), [1, 4]);  # unchanged
%! result(1).data = 5;
%! assert (obj1.data, 5);  # stress test handle semantics
%! ## Make it into a 3-D array
%! arr = cat (3, arr, arr);
%! result = permute (arr, [1, 2, 3]);
%! assert (size (result), [2, 1, 4]);  # [1, 4, 2] -> [2, 1, 4]

## Test classdef transpose and ctranspose

## scalar transpose - should return scalar unchanged
%!test
%! obj = foo_value_class (4, 48, 50000);
%! result = transpose (obj);
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 4);  # stress test value semantics

## previous test, but with handle classes
%!test
%! obj = foo_handle_class (4, 48, 50000);
%! result = transpose (obj);
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 2);  # stress test handle semantics

## scalar transpose operator - should return scalar unchanged
%!test
%! obj = foo_value_class (4, 48, 50000);
%! result = obj.';  # Test .' operator
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 4);  # stress test value semantics

## previous test, but with handle classes
%!test
%! obj = foo_handle_class (4, 48, 50000);
%! result = obj.';  # Test .' operator
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 2);  # stress test handle semantics

## scalar ctranspose - should work same as transpose for classdef
%!test
%! obj = foo_value_class (4, 48, 50000);
%! result = ctranspose (obj);
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 4);  # stress test value semantics

## previous test, but with handle classes
%!test
%! obj = foo_handle_class (4, 48, 50000);
%! result = ctranspose (obj);
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 2);  # stress test handle semantics

## scalar ctranspose operator - should work same as transpose for classdef
%!test
%! obj = foo_value_class (4, 48, 50000);
%! result = obj';  # Test ' operator
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 4);  # stress test value semantics

## previous test, but with handle classes
%!test
%! obj = foo_handle_class (4, 48, 50000);
%! result = obj';  # Test ' operator
%! assert (obj.rate, result.rate);
%! assert (obj.term, result.term);
%! assert (obj.principle, result.principle);
%! assert (size (result), [1, 1]);
%! obj.rate = 2;
%! assert (result.rate, 2);  # stress test handle semantics

## 1-D array transpose, dims [1 3] -> dims[3 1], value classes
%!test
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! arr = [obj1, obj2, obj3];  # 1x3 row vector
%! result = transpose (arr);
%! assert (size (result), [3, 1]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(3,1).rate, arr(1,3).rate);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! arr = [obj1, obj2, obj3];  # 1x3 row vector
%! result = transpose (arr);
%! assert (size (result), [3, 1]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(3,1).rate, arr(1,3).rate);
%! arr(1,1).rate = 6;  # stress test handle semantics
%! assert (result(1,1).rate, arr(1,1).rate);

## 1-D array transpose, dims [3 1] -> [1 3], value classes
%!test
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! arr = [obj1; obj2; obj3];  # 3x1 column vector
%! result = arr.';
%! assert (size (result), [1, 3]);
%! assert (result(1).rate, obj1.rate);
%! assert (result(2).rate, obj2.rate);
%! assert (result(3).rate, obj3.rate);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! arr = [obj1; obj2; obj3];  # 3x1 column vector
%! result = arr.';
%! assert (size (result), [1, 3]);
%! assert (result(1).rate, obj1.rate);
%! assert (result(2).rate, obj2.rate);
%! assert (result(3).rate, obj3.rate);
%! arr(1).rate = 6;  # stress test handle semantics
%! assert (result(1).rate, obj1.rate);

## 2-D array transpose, dims [2 2] -> [2 2]
%!test
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! obj4 = foo_value_class (2, 24, 40000);
%! arr = [obj1, obj2; obj3, obj4];  # 2x2 matrix
%! result = transpose (arr);
%! assert( size (result), [2, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! obj4 = foo_handle_class (2, 24, 40000);
%! arr = [obj1, obj2; obj3, obj4];  # 2x2 matrix
%! result = transpose (arr);
%! assert( size (result), [2, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);
%! arr(1,1).rate = 6;  # stress test handle semantics
%! assert (result(1,1).rate, obj1.rate);

## 2-D array transpose, dims [2 3] -> [3 2]
%!test
%! obj1 = foo_value_class (1, 12, 10000);
%! obj2 = foo_value_class (2, 24, 20000);
%! obj3 = foo_value_class (3, 36, 30000);
%! obj4 = foo_value_class (4, 48, 40000);
%! obj5 = foo_value_class (5, 60, 50000);
%! obj6 = foo_value_class (6, 72, 60000);
%! arr = [obj1, obj2, obj3; obj4, obj5, obj6];  # 2x3 matrix
%! result = arr';
%! assert (size (result), [3, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);
%! assert (result(3,1).rate, arr(1,3).rate);
%! assert (result(3,2).rate, arr(2,3).rate);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (1, 12, 10000);
%! obj2 = foo_handle_class (2, 24, 20000);
%! obj3 = foo_handle_class (3, 36, 30000);
%! obj4 = foo_handle_class (4, 48, 40000);
%! obj5 = foo_handle_class (5, 60, 50000);
%! obj6 = foo_handle_class (6, 72, 60000);
%! arr = [obj1, obj2, obj3; obj4, obj5, obj6];  # 2x3 matrix
%! result = arr';
%! assert (size (result), [3, 2]);
%! assert (result(1,1).rate, arr(1,1).rate);
%! assert (result(1,2).rate, arr(2,1).rate);
%! assert (result(2,1).rate, arr(1,2).rate);
%! assert (result(2,2).rate, arr(2,2).rate);
%! assert (result(3,1).rate, arr(1,3).rate);
%! assert (result(3,2).rate, arr(2,3).rate);
%! arr(1,1).rate = 6;  # stress test handle semantics
%! assert (result(1,1).rate, obj1.rate);

## ctranspose on arrays - should work same as transpose
%!test
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! arr = [obj1, obj2];
%! result1 = transpose (arr);
%! result2 = ctranspose (arr);
%! assert (size (result1), size (result2));
%! assert (result1(1).rate, result2(1).rate);
%! assert (result1(2).rate, result2(2).rate);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! arr = [obj1, obj2];
%! result1 = transpose (arr);
%! result2 = ctranspose (arr);
%! assert (size (result1), size (result2));
%! assert (result1(1).rate, result2(1).rate);
%! assert (result1(2).rate, result2(2).rate);

## double transpose returns original
%!test
%! obj1 = foo_value_class (4, 48, 50000);
%! obj2 = foo_value_class (3, 36, 25000);
%! obj3 = foo_value_class (5, 60, 75000);
%! obj4 = foo_value_class (2, 24, 40000);
%! arr = [obj1, obj2; obj3, obj4];
%! result = transpose (transpose (arr));
%! assert (size (result), size (arr));
%! assert ([result.rate], [arr.rate]);

## previous test, but with handle classes
%!test
%! obj1 = foo_handle_class (4, 48, 50000);
%! obj2 = foo_handle_class (3, 36, 25000);
%! obj3 = foo_handle_class (5, 60, 75000);
%! obj4 = foo_handle_class (2, 24, 40000);
%! arr = [obj1, obj2; obj3, obj4];
%! result = transpose (transpose (arr));
%! assert (size (result), size (arr));
%! assert ([result.rate], [arr.rate]);

## test if transpose/ctranspose throws an error for classdef arrays of dim >2
##
## this test has four parts to it
## *.1) (value classes) show that direct function call throws an error
## *.2) (handle classes) show that direct function call throws an error
## *.3) (value classes) show that operator usage throws an error
## *.4) (handle classes) show that operator usage throws an error

## 1.1) (value classes) show that direct function call "transpose" throws an error
%!error <transpose not defined for N-D objects of value_class class>
%! arr(1,1,3) = value_class ();
%! result = transpose (arr);

## 1.2) (handle classes) show that direct function call "transpose" throws an error
%!error <transpose not defined for N-D objects of handle_class class>
%! arr(1,1,3) = handle_class ();
%! result = transpose (arr);

## 1.3) (value classes) show that operator "transpose" usage throws an error
%!error <transpose not defined for N-D objects of value_class class>
%! arr(1,1,3) = value_class ();
%! result = arr.';

## 1.4) (handle classes) show that operator "transpose" usage throws an error
%!error <transpose not defined for N-D objects of handle_class class>
%! arr(1,1,3) = handle_class ();
%! result = arr.';

## 2.1) (value classes) show that direct function call "ctranspose" throws an error
%!error <ctranspose not defined for N-D objects of value_class class>
%! arr(1,1,3) = value_class ();
%! result = ctranspose (arr);

## 2.2) (handle classes) show that direct function call "ctranspose" throws an error
%!error <ctranspose not defined for N-D objects of handle_class class>
%! arr(1,1,3) = handle_class ();
%! result = ctranspose (arr);

## 2.3) (value classes) show that operator "ctranspose" usage throws an error
%!error <ctranspose not defined for N-D objects of value_class class>
%! arr(1,1,3) = value_class ();
%! result = arr';

## 2.4) (handle classes) show that operator "ctranspose" usage throws an error
%!error <ctranspose not defined for N-D objects of handle_class class>
%! arr(1,1,3) = handle_class ();
%! result = arr';

## test overloaded "transpose" method for value classes
##
## see "overloaded_transpose_class.m" for more specifics
##
## NOTE: "overloaded_transpose_class" does not overload "ctranspose"
## likewise with the handle class version
##
## this test has three parts to it
## 1.1) test direct call to "transpose", value classes
%!test
%! obj1 = overloaded_transpose_class ();
%! obj2 = overloaded_transpose_class ();
%! obj3 = overloaded_transpose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = transpose (arr);
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 1.2) test direct call to "transpose", handle classes
%!test
%! obj1 = overloaded_transpose_class_handle ();
%! obj2 = overloaded_transpose_class_handle ();
%! obj3 = overloaded_transpose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = transpose (arr);
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 2.1) test that the .' operator calls the overloaded method, value classes
%!test
%! obj1 = overloaded_transpose_class ();
%! obj2 = overloaded_transpose_class ();
%! obj3 = overloaded_transpose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 2.2) test that the .' operator calls the overloaded method, handle classes
%!test
%! obj1 = overloaded_transpose_class_handle ();
%! obj2 = overloaded_transpose_class_handle ();
%! obj3 = overloaded_transpose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 3.1) test that the ' operator does NOT call the overloaded method, value classes
%!test
%! obj1 = overloaded_transpose_class ();
%! obj2 = overloaded_transpose_class ();
%! obj3 = overloaded_transpose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr';
%! assert (size (result), [3, 1]);  # regular ctranspose
%! assert (result(1,1).data, [1, 2, 3]);
%! assert (result(2,1).data, [4, 5, 6]);
%! assert (result(3,1).data, [7, 8, 9]);

## 3.2) test that the ' operator does NOT call the overloaded method, handle classes
%!test
%! obj1 = overloaded_transpose_class_handle ();
%! obj2 = overloaded_transpose_class_handle ();
%! obj3 = overloaded_transpose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr';
%! assert (size (result), [3, 1]);  # regular ctranspose
%! assert (result(1,1).data, [1, 2, 3]);
%! assert (result(2,1).data, [4, 5, 6]);
%! assert (result(3,1).data, [7, 8, 9]);

## test overloaded "ctranspose" method for value classes
##
## see "overloaded_ctranspose_class.m" for more specifics
##
## NOTE: "overloaded_ctranspose_class" does not overload "transpose"
## likewise with the handle class version
##
## this test has three parts to it
## 1.1) test direct call to "ctranspose", value classes
%!test
%! obj1 = overloaded_ctranspose_class ();
%! obj2 = overloaded_ctranspose_class ();
%! obj3 = overloaded_ctranspose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = ctranspose (arr);
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 1.2) test direct call to "ctranspose", handle classes
%!test
%! obj1 = overloaded_ctranspose_class_handle ();
%! obj2 = overloaded_ctranspose_class_handle ();
%! obj3 = overloaded_ctranspose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = ctranspose (arr);
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 2.1) test that the .' operator calls the overloaded method, value classes
%!test
%! obj1 = overloaded_ctranspose_class ();
%! obj2 = overloaded_ctranspose_class ();
%! obj3 = overloaded_ctranspose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr';
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 2.2) test that the .' operator calls the overloaded method, handle classes
%!test
%! obj1 = overloaded_ctranspose_class_handle ();
%! obj2 = overloaded_ctranspose_class_handle ();
%! obj3 = overloaded_ctranspose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = ctranspose (arr);
%! assert (size (result), [1, 3]);  # unchanged
%! assert (result(1,1).data, [1; 2; 3]);
%! assert (result(1,2).data, [4; 5; 6]);
%! assert (result(1,3).data, [7; 8; 9]);

## 3.1) test that the .' operator does NOT call the overloaded method, value classes
%!test
%! obj1 = overloaded_ctranspose_class ();
%! obj2 = overloaded_ctranspose_class ();
%! obj3 = overloaded_ctranspose_class ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [3, 1]);  # regular transpose
%! assert (result(1,1).data, [1, 2, 3]);
%! assert (result(2,1).data, [4, 5, 6]);
%! assert (result(3,1).data, [7, 8, 9]);

## 3.2) test that the .' operator does NOT call the overloaded method, handle classes
%!test
%! obj1 = overloaded_ctranspose_class_handle ();
%! obj2 = overloaded_ctranspose_class_handle ();
%! obj3 = overloaded_ctranspose_class_handle ();
%! obj1.data = [1, 2, 3];
%! obj2.data = [4, 5, 6];
%! obj3.data = [7, 8, 9];
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [3, 1]);  # regular transpose
%! assert (result(1,1).data, [1, 2, 3]);
%! assert (result(2,1).data, [4, 5, 6]);
%! assert (result(3,1).data, [7, 8, 9]);

## make sure that default transpose doesn't call overridden permute
##
## Default transpose is essentially the same thing as "permute(A, [2, 1])".
## We want to make sure that default transpose does not call to this overrided
## permute function (which will essentially run "permute(A, [1, 2])").
%!test
%! obj1 = overloaded_permute_class ();
%! obj2 = overloaded_permute_class ();
%! obj3 = overloaded_permute_class ();
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [3, 1]);  # regular transpose

## same as previous test, but for handle classes
%!test
%! obj1 = overloaded_permute_class_handle ();
%! obj2 = overloaded_permute_class_handle ();
%! obj3 = overloaded_permute_class_handle ();
%! arr = [obj1, obj2, obj3];
%! result = arr.';
%! assert (size (result), [3, 1]);  # regular transpose

## same as last two tests, but testing "ctranspose"
%!test
%! obj1 = overloaded_permute_class ();
%! obj2 = overloaded_permute_class ();
%! obj3 = overloaded_permute_class ();
%! arr = [obj1, obj2, obj3];
%! result = arr';
%! assert (size (result), [3, 1]);  # regular ctranspose

## same as previous test, but for handle classes
%!test
%! obj1 = overloaded_permute_class_handle ();
%! obj2 = overloaded_permute_class_handle ();
%! obj3 = overloaded_permute_class_handle ();
%! arr = [obj1, obj2, obj3];
%! result = arr';
%! assert (size (result), [3, 1]);  # regular ctranspose

## Test classdef resize method

## test resize method, scalar input and scalar output
%!test
%! obj = value_class ();
%! obj.a = 1;
%! result = resize (obj, 1);
%! assert (size (result), [1, 1]);
%! assert (obj.a, 1);
%! result.a = 2;  # stress test value semantics
%! assert (obj.a, 1);

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! obj.a = 1;
%! result = resize (obj, 1);
%! assert (size (result), [1, 1]);
%! assert (obj.a, 1);
%! result.a = 2;  # stress test handle semantics
%! assert (obj.a, 2);

## test resize method, scalar input with constructor that requires arguments
##
## Rationale: resizing an input array to be larger requires the classdef to
## implement a default (no-argument) constructor.  We want to ensure that the
## default constructor is not required when the output array is smaller or
## equal in size to the input array.
##
%!test
%! obj = class_pair_elem (1);
%! result = resize (obj, 1);
%! assert (size (result), [1, 1]);
%! assert (obj.value, 1);
%! result.value = 2;  # stress test value semantics
%! assert (obj.value, 1);

## previous test, but with handle classes
%!test
%! obj = class_pair_elem_handle (1);
%! result = resize (obj, 1);
%! assert (size (result), [1, 1]);
%! assert (obj.value, 1);
%! result.value = 2;  # stress test handle semantics
%! assert (obj.value, 2);

## test resize method to make empty 0x0 arrays
%!test
%! obj = value_class ();
%! result = resize (obj, 0);
%! assert (size (result), [0, 0]);
%! assert (class (result), 'value_class');

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! result = resize (obj, 0);
%! assert (size (result), [0, 0]);
%! assert (class (result), 'handle_class');

## test resize method to make empty 0x1 arrays
%!test
%! obj = value_class ();
%! result = resize (obj, 0, 1);
%! assert (size (result), [0, 1]);
%! assert (class (result), 'value_class');

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! result = resize (obj, 0, 1);
%! assert (size (result), [0, 1]);
%! assert (class (result), 'handle_class');

## test resize method to make empty 1x0 arrays
%!test
%! obj = value_class ();
%! result = resize (obj, 1, 0);
%! assert (size (result), [1, 0]);
%! assert (class (result), 'value_class');

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! result = resize (obj, 1, 0);
%! assert (size (result), [1, 0]);
%! assert (class (result), 'handle_class');

## test resize method, scalar input and array 1x3 output, default constructor
%!test
%! obj = value_class ();
%! obj.a = 1;
%! result = resize (obj, 1, 3);
%! assert (size (result), [1, 3]);
%! assert (result(1).a, 1);
%! assert (result(2).a, []);
%! assert (result(3).a, []);

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! obj.a = 1;
%! result = resize (obj, 1, 3);
%! assert (size (result), [1, 3]);
%! assert (result(1).a, 1);
%! assert (result(2).a, []);
%! assert (result(3).a, []);
%! result(2).a = 2;  # each entry should be a unique handle object
%! assert (result(1).a, 1);
%! assert (result(2).a, 2);
%! assert (result(3).a, []);

## test resize method, scalar input and array 3x1 output, default constructor
%!test
%! obj = value_class ();
%! obj.a = 1;
%! result = resize (obj, 3, 1);
%! assert (size (result), [3, 1]);
%! assert (result(1).a, 1);
%! assert (result(2).a, []);
%! assert (result(3).a, []);

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! obj.a = 1;
%! result = resize (obj, 3, 1);
%! assert (size (result), [3, 1]);
%! assert (result(1).a, 1);
%! assert (result(2).a, []);
%! assert (result(3).a, []);
%! result(2).a = 2;  # each entry should be a unique handle object
%! assert (result(1).a, 1);
%! assert (result(2).a, 2);
%! assert (result(3).a, []);

## test resize method, scalar input and array 3x3 output, default constructor
%!test
%! obj = value_class ();
%! obj.a = 1;
%! result = resize (obj, 3, 3);
%! assert (size (result), [3, 3]);
%! assert (result(1,1).a, 1);
%! assert (result(2,2).a, []);
%! assert (result(3,3).a, []);

## previous test, but with handle classes
%!test
%! obj = handle_class ();
%! obj.a = 1;
%! result = resize (obj, 3, 3);
%! assert (size (result), [3, 3]);
%! assert (result(1,1).a, 1);
%! assert (result(2,2).a, []);
%! assert (result(3,3).a, []);
%! result(2,2).a = 2;  # each entry should be a unique handle object
%! assert (result(1,1).a, 1);
%! assert (result(2,2).a, 2);
%! assert (result(3,3).a, []);

## test resize method, array 2x2 input and array 4x4 output, default constructor
%!test
%! arr = [ value_class(), value_class() ; value_class(), value_class() ];
%! arr(1,1).a = 1;
%! arr(1,2).a = 2;
%! arr(2,1).a = 3;
%! arr(2,2).a = 4;
%! result = resize (arr, 4, 4);
%! assert (size (result), [4, 4]);
%! assert (result(1,1).a, 1);
%! assert (result(1,2).a, 2);
%! assert (result(2,1).a, 3);
%! assert (result(2,2).a, 4);
%! assert (result(3,3).a, []);
%! assert (result(4,4).a, []);

## previous test, but with handle classes
%!test
%! arr = [ handle_class(), handle_class() ; handle_class(), handle_class() ];
%! arr(1,1).a = 1;
%! arr(1,2).a = 2;
%! arr(2,1).a = 3;
%! arr(2,2).a = 4;
%! result = resize (arr, 4, 4);
%! assert (size (result), [4, 4]);
%! assert (result(1,1).a, 1);
%! assert (result(1,2).a, 2);
%! assert (result(2,1).a, 3);
%! assert (result(2,2).a, 4);
%! assert (result(3,3).a, []);
%! assert (result(4,4).a, []);
%! result(3,3).a = 10;
%! assert (result(1,1).a, 1);
%! assert (result(1,2).a, 2);
%! assert (result(2,1).a, 3);
%! assert (result(2,2).a, 4);
%! assert (result(3,3).a, 10);
%! assert (result(4,4).a, []);

## Additional test resize of classdef objects
## Using built-in classdef (inputParser()).

%!test
%! ## Test resize of scalar classdef object to array
%! obj = inputParser ();  # use classdef with implementation in core Octave
%! obj.KeepUnmatched = true;
%! arr = resize (obj, [2, 3]);
%! assert (size (arr), [2, 3]);
%! assert (arr(1,1).KeepUnmatched, true);
%! ## New elements should be default-constructed
%! assert (arr(1,2).KeepUnmatched, false);

%!test
%! ## Resize to empty
%! obj = inputParser ();
%! arr = resize (obj, [0, 5]);
%! assert (size (arr), [0, 5]);
%! assert (numel (arr), 0);

%!test
%! ## Resize scalar to scalar
%! obj = inputParser ();
%! obj.CaseSensitive = true;
%! obj2 = resize (obj, [1, 1]);
%! assert (size (obj2), [1, 1]);
%! assert (obj2.CaseSensitive, true);

%!test
%! ## Resize to 3-D
%! obj = inputParser ();
%! arr = resize (obj, [2, 2, 2]);
%! assert (size (arr), [2, 2, 2]);
%! assert (numel (arr), 8);

## test resize method, scalar input and array 1x3 output, no default constructor
## FIXME: provide a proper error message when the default construction of a
## classdef object fails.  Right now, the error message is something like
## <'value' undefined near line 7, column 20>, but that is the actual failure
## point in the .m file code and not the general gist of what went wrong.
%!error
%! obj = class_pair_elem (1);
%! result = resize (obj, 1, 3);

## test resize method, array 1x2 input and array 1x3 output, no default constructor
%!error
%! obj = [ class_pair_elem(1); class_pair_elem(2) ];
%! result = resize (obj, 1, 3);

## arr(i) = [] deletion syntax tests (bug #55983).

## test arr(i) = [] deletion syntax on single index positions
%!test <*55983>
%! arr(5) = value_class ();
%! arr(1).a = 1;
%! arr(2).a = 2;
%! arr(3).a = 3;
%! arr(4).a = 4;
%! arr(5).a = 5;
%! arr(4) = [];
%! assert (size (arr), [1, 4]);
%! assert ([arr.a], [1, 2, 3, 5]);
%! arr(1:2) = [];
%! assert (size (arr), [1, 2]);
%! assert ([arr.a], [3, 5]);

## previous test, but with handle classes
%!test <*55983>
%! arr(5) = handle_class ();
%! arr(1).a = 1;
%! arr(2).a = 2;
%! arr(3).a = 3;
%! arr(4).a = 4;
%! arr(5).a = 5;
%! arr(4) = [];
%! assert (size (arr), [1, 4]);
%! assert ([arr.a], [1, 2, 3, 5]);
%! arr(1:2) = [];
%! assert (size (arr), [1, 2]);
%! assert ([arr.a], [3, 5]);

## test arr(i) = [] deletion syntax on multiple index positions
%!test <*55983>
%! arr(5,5) = value_class ();
%! for i = 1:numel (arr)
%!   arr(i).a = i;
%! endfor
%! arr(:,4) = [];
%! assert (size (arr), [5, 4]);
%! assert ([arr(:,1).a], [1, 2, 3, 4, 5]);
%! assert ([arr(:,2).a], [6, 7, 8, 9, 10]);
%! assert ([arr(:,3).a], [11, 12, 13, 14, 15]);
%! assert ([arr(:,4).a], [21, 22, 23, 24, 25]);
%! arr(3:4,:) = [];
%! assert (size (arr), [3, 4]);
%! assert ([arr(:,1).a], [1, 2, 5]);
%! assert ([arr(:,2).a], [6, 7, 10]);
%! assert ([arr(:,3).a], [11, 12, 15]);
%! assert ([arr(:,4).a], [21, 22, 25]);

## previous test, but with handle classes
%!test <*55983>
%! arr(5,5) = handle_class ();
%! for i = 1:numel (arr)
%!   arr(i).a = i;
%! endfor
%! arr(:,4) = [];
%! assert (size (arr), [5, 4]);
%! assert ([arr(:,1).a], [1, 2, 3, 4, 5]);
%! assert ([arr(:,2).a], [6, 7, 8, 9, 10]);
%! assert ([arr(:,3).a], [11, 12, 13, 14, 15]);
%! assert ([arr(:,4).a], [21, 22, 23, 24, 25]);
%! arr(3:4,:) = [];
%! assert (size (arr), [3, 4]);
%! assert ([arr(:,1).a], [1, 2, 5]);
%! assert ([arr(:,2).a], [6, 7, 10]);
%! assert ([arr(:,3).a], [11, 12, 15]);
%! assert ([arr(:,4).a], [21, 22, 25]);

## test arr(i) = [] fails if more than one non-colon index is supplied
%!error <a null assignment can only have one non-colon index>
%! arr(2,2) = value_class ();
%! arr(2,2) = [];

## previous test, but for handle classes
%!error <a null assignment can only have one non-colon index>
%! arr(2,2) = value_class ();
%! arr(2,2) = [];

## test that array deletion syntax on entire array returns a 0x0 object,
## value classes
%!test <*55983>
%! arr(2) = value_class ();
%! arr(:) = [];
%! assert (size (arr), [0, 0]);
%! assert (class (arr), 'value_class');

## previous test, but with handle classes
%!test <*55983>
%! arr(2) = handle_class ();
%! arr(:) = [];
%! assert (size (arr), [0, 0]);
%! assert (class (arr), 'handle_class');

## test that array deletion syntax on row vector returns a 1x0 object,
## value classes
%!test <*55983>
%! arr(2) = value_class ();
%! arr(2) = [];
%! arr(1) = [];
%! assert (size (arr), [1, 0]);
%! assert (class (arr), 'value_class');

## previous test, but with handle classes
%!test <*55983>
%! arr(2) = handle_class ();
%! arr(2) = [];
%! arr(1) = [];
%! assert (size (arr), [1, 0]);
%! assert (class (arr), 'handle_class');

## test that array deletion syntax on column vector returns a 0x1 object,
## value classes
%!test <*55983>
%! arr(2,1) = value_class ();
%! arr(2,:) = [];
%! arr(1,:) = [];
%! assert (size (arr), [0, 1]);
%! assert (class (arr), 'value_class');

## previous test, but with handle classes
%!test <*55983>
%! arr(2,1) = handle_class ();
%! arr(2,:) = [];
%! arr(1,:) = [];
%! assert (size (arr), [0, 1]);
%! assert (class (arr), 'handle_class');

## "all" and "any" tests

## error on calling "all" on a classdef with no overloaded "all" method
%!error <wrong type argument 'object'>
%! obj = value_class ();
%! all (obj);

## previous test, but with handle classes
%!error <wrong type argument 'object'>
%! obj = handle_class ();
%! all (obj);

## error on calling "all" on a classdef ARRAY with no overloaded "all" method
%!error <wrong type argument 'object'>
%! obj(1, 2) = value_class ();
%! all (obj);

## previous test, but with handle classes
%!error <wrong type argument 'object'>
%! obj(1, 2) = handle_class ();
%! all (obj);

## call "all" method when present inside a classdef
%!test
%! obj = overloaded_all_class ();
%! assert (all (obj), -1);

## previous test, but with handle classes
%!test
%! obj = overloaded_all_class_handle ();
%! assert (all (obj), -1);

## error on calling "any" on a classdef with no overloaded "any" method
%!error <wrong type argument 'object'>
%! obj = value_class ();
%! any (obj);

## previous test, but with handle classes
%!error <wrong type argument 'object'>
%! obj = handle_class ();
%! any (obj);

## error on calling "any" on a classdef ARRAY with no overloaded "any" method
%!error <wrong type argument 'object'>
%! obj(1, 2) = value_class ();
%! any (obj);

## previous test, but with handle classes
%!error <wrong type argument 'object'>
%! obj(1, 2) = handle_class ();
%! any (obj);

## call "any" method when present inside a classdef
%!test
%! obj = overloaded_any_class ();
%! assert (any (obj), -1);

## previous test, but with handle classes
%!test
%! obj = overloaded_any_class_handle ();
%! assert (any (obj), -1);

## save classdef object with overloaded subsref in struct
%!test <*67894>
%! file_format = {'-binary', '-float-binary', '-text', '-v6'};
%! for i_format = 1:numel (file_format)
%!   S.obj = overloaded_subsref ();
%!   S.obj.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'S');
%!     clear S;
%!     load (savefile);
%!     assert (S.obj.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

%!testif HAVE_HDF5 <*67894>
%! file_format = {'-hdf5', '-float-hdf5'};
%! for i_format = 1:numel (file_format)
%!   S.obj = overloaded_subsref ();
%!   S.obj.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'S');
%!     clear S;
%!     load (savefile);
%!     assert (S.obj.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

%!testif HAVE_ZLIB <*67894>
%! file_format = {'-v7'};
%! for i_format = 1:numel (file_format)
%!   S.obj = overloaded_subsref ();
%!   S.obj.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'S');
%!     clear S;
%!     load (savefile);
%!     assert (S.obj.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

## save classdef object with overloaded subsref in cell
%!test <*67894>
%! file_format = {'-binary', '-float-binary', '-text', '-v6'};
%! for i_format = 1:numel (file_format)
%!   C{1} = overloaded_subsref ();
%!   C{1}.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'C');
%!     clear C;
%!     load (savefile);
%!     assert (C{1}.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

%!testif HAVE_HDF5 <*67894>
%! file_format = {'-hdf5', '-float-hdf5'};
%! for i_format = 1:numel (file_format)
%!   C{1} = overloaded_subsref ();
%!   C{1}.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'C');
%!     clear C;
%!     load (savefile);
%!     assert (C{1}.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

%!testif HAVE_ZLIB <*67894>
%! file_format = {'-v7'};
%! for i_format = 1:numel (file_format)
%!   C{1} = overloaded_subsref ();
%!   C{1}.a = 1;
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'C');
%!     clear C;
%!     load (savefile);
%!     assert (C{1}.a, 1);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

%!test <*59775>
%! m = class_bug59775A ([1, 2, 3]);
%! assert ([m.A], [1, 1, 1]);

%!test <*59775>
%! m = class_bug59775B ([1, 2, 3]);
%! assert ([m.A], [1, 2, 3]);

%!test <*59775>
%! m = class_bug59775B ([1, 3, 5; 2, 4, 6]);
%! assert ([m.A], [1, 2, 3, 4, 5, 6]);

## A handle to a classdef constructor does not define the class again
%!test <*60791>
%! obj1 = class_bug60791 (1);
%! fh = @class_bug60791;
%! obj2 = class_bug60791 (2);
%! assert (obj2.p, 2);

%!test <*60791>
%! obj1 = class_bug60791 (1);
%! fh = @class_bug60791;
%! obj2 = fh (3);
%! assert (obj2.p, 3);

## Assignment from outside the class still calls the overloaded subsasgn
%!test <*60791>
%! obj = class_bug60791 (1);
%! obj.p = 5;
%! assert (obj.p, 1);

## Default values of properties are evaluated once the class is defined, so
## they may refer to the class, its constant properties, and its methods
%!assert <*65214> (class_default_const_ref.B, 2)

%!assert <*65214> (class_default_forward_ref.A, 2)

%!error <invalid default value for property 'A' in class 'class_default_cycle': property 'A' in class 'class_default_cycle' cannot be used in its own definition>
%! class_default_cycle.A;

%!test <*65214>
%! obj = class_default_nonconst_ref ();
%! assert (obj.B, 2);

%!test <*52582>
%! obj = class_default_static_method ();
%! assert (obj.B, 2);

%!assert <*52582> (class_default_static_method.C, 3)

%!test <*52582>
%! obj = class_default_private ();
%! assert (obj.v, 7);

%!error <invalid default value for property 'M' in class 'class_default_other_private': meta.class: property 'K' has private access and cannot be obtained in this context>
%! class_default_other_private.M;

%!test <*52582>
%! obj = class_default_handle ();
%! assert (obj.c2, 2);

%!error <invalid default value for property 'B' in class 'class_default_bare_name': 'A' undefined near line 4, column 9>
%! class_default_bare_name.B;

## A class whose definition failed raises the same error again
%!error <invalid default value for property 'B' in class 'class_default_fail': 'class_default_fail_undefined' undefined near line 4, column 32>
%! class_default_fail.B;

%!error <invalid default value for property 'B' in class 'class_default_fail': 'class_default_fail_undefined' undefined near line 4, column 32>
%! class_default_fail.B;

## A handle object held by a constant property may be changed, but the
## constant property itself is never assigned
%!test <*67512>
%! obj = class_bug67512 ();
%! obj.Data.Data1 = 3;
%! assert (obj.Data.Data1, 3);

%!test <*67512>
%! obj1 = class_bug67512 ();
%! obj2 = class_bug67512 ();
%! obj1.Data.Data2 = 4;
%! assert (obj2.Data.Data2, 4);

%!test <*67512>
%! obj = class_bug67512 ();
%! obj.Arr(2).Data1 = 5;
%! assert (class_bug67512.Arr(2).Data1, 5);

%!test <*67512>
%! objs = [class_bug67512(), class_bug67512()];
%! objs(2).Data.Data1 = 6;
%! assert (objs(1).Data.Data1, 6);

%!test <*67512>
%! obj = class_bug67512 ();
%! obj.H.h.Data1 = 7;
%! assert (class_bug67512.H.h.Data1, 7);

%!test <*67512>
%! obj = class_bug67512 ();
%! obj.C{1}.Data1 = 8;
%! assert (class_bug67512.C{1}.Data1, 8);

%!error <subsasgn: cannot assign constant property: Data>
%! obj = class_bug67512 ();
%! obj.Data = 1;

%!error <subsasgn: cannot assign constant property: Arr>
%! obj = class_bug67512 ();
%! obj.Arr(2) = class_bug67512_data ();

%!error <subsasgn: cannot assign constant property: S>
%! obj = class_bug67512 ();
%! obj.S.f = 2;

%!error <subsasgn: cannot assign constant property: C>
%! obj = class_bug67512 ();
%! obj.C{1} = 5;

## Assigning to part of a property changes only that object
%!test <*65060>
%! obj1 = class_bug65060 ();
%! obj2 = obj1;
%! obj1.p(2) = 5;
%! assert (obj2.p, [1, 2, 3]);

%!test <*65060>
%! obj1 = class_bug65060 ();
%! obj1.p(2) = 5;
%! obj2 = class_bug65060 ();
%! assert (obj2.p, [1, 2, 3]);

%!test <*65060>
%! obj = class_bug65060 ();
%! obj.p(5) = 9;
%! assert (obj.p, [1, 2, 3, 0, 9]);

%!test <*65060>
%! obj1 = class_bug65060_handle ();
%! obj2 = obj1;
%! obj1.p(2) = 5;
%! assert (obj2.p, [1, 5, 3]);

%!test <*65060>
%! obj = class_bug65060_ctor ();
%! assert ([obj.p; obj.q], [1, 2, 3; 2, 4, 6]);

## A failed assignment to part of a property leaves the property unchanged
%!test <*65060>
%! obj = class_bug65060 ();
%! try
%!   obj.p(0) = 1;
%! end_try_catch
%! assert (obj.p, [1, 2, 3]);

## A comma-separated list assigns one value to the property of each element
## of an object array.
%!test <*68108>
%! m(1,3) = value_class ();
%! c = num2cell (1:3);
%! [m.a] = c{:};
%! assert ([m.a], [1, 2, 3]);

%!test <*68108>
%! m = [handle_class(), handle_class()];
%! c = {1, 2};
%! [m.a] = c{:};
%! assert ([m.a], [1, 2]);

%!test <*68108>
%! m = [value_class(), value_class(); value_class(), value_class()];
%! c = {1, 2, 3, 4};
%! [m.a] = c{:};
%! assert ([m(2,1).a, m(1,2).a], [2, 3]);

%!test <*68108>
%! m = [value_class(), value_class(), value_class()];
%! [m.a] = deal (5);
%! assert ([m.a], [5, 5, 5]);

%!test <*68108>
%! m = [value_class(), value_class(), value_class()];
%! [m(2:3).a] = deal (7, 8);
%! assert ({m.a}, {[], 7, 8});

%!test <*68108>
%! m = [value_class(), value_class(), value_class()];
%! [m([1, 3]).a] = deal (7, 8);
%! assert ({m.a}, {7, [], 8});

## An index past the end of the array creates the new elements.
%!test <*68108>
%! m = [value_class(), value_class()];
%! [m(2:3).a] = deal (7, 8);
%! assert ({m.a}, {[], 7, 8});

## The set method of the property runs for each element.
%!test <*68108>
%! m = [class_bug68108_set(), class_bug68108_set()];
%! c = {1, 2};
%! [m.A] = c{:};
%! assert ([m.A], [10, 20]);

## Elements of a value class shared with another array are not changed.
%!test <*68108>
%! m = [value_class(), value_class()];
%! b = m;
%! c = {1, 2};
%! [m.a] = c{:};
%! assert ({b.a}, {[], []});

%!test <*68108>
%! obj = class_bug68108_ctor (3);
%! assert ([obj.A], [1, 2, 3]);

%!test <*68108>
%! m = [value_class(), value_class()];
%! [m.a, x] = deal (1, 2, 3);
%! assert ([m.a, x], [1, 2, 3]);

## An empty list leaves an empty object array unchanged.
%!test <*68108>
%! m = value_class ();
%! m(1) = [];
%! c = {};
%! [m.a] = c{:};
%! assert (size (m), [1, 0]);

%!error <some elements undefined in return list>
%! m = [value_class(), value_class(), value_class()];
%! c = {1, 2};
%! [m.a] = c{:};

## Metaclass tests

## Not a complete test. Right now, Events is not implemented
## yet, so it can't be checked for its class. However, it's not
## marked as an xtest yet because the rest of the test is still
## useful for troubleshooting regressions.
%!test <*62000>
%! mc = ?handle;
%! assert (class (mc.Abstract), 'logical');
%! assert (class (mc.ConstructOnLoad), 'logical');
%! assert (class (mc.Description), 'char');
%! assert (class (mc.DetailedDescription), 'char');
%! ## Not implemented yet
%! #assert (class (mc.EventList), 'meta.events');
%! assert (class (mc.HandleCompatible), 'logical');
%! assert (class (mc.Hidden), 'logical');
%! assert (class (mc.InferiorClasses), 'meta.class');
%! assert (class (mc.MethodList), 'meta.method');
%! assert (class (mc.Name), 'char');
%! assert (class (mc.PropertyList), 'meta.property');
%! assert (class (mc.Sealed), 'logical');
%! assert (class (mc.SuperclassList), 'meta.class');

## Verify that `handle`'s metaclass is correct
%!xtest
%! mc = ?handle;
%! assert (mc.Abstract, true);
%! assert (mc.ConstructOnLoad, true);
%! assert (mc.Description, '');
%! assert (mc.DetailedDescription, '');
%! assert (mc.Enumeration, false);
%! #assert ([mc.EventList.Name], ['ObjectBeingDestroyed'])
%! assert (mc.HandleCompatible, true);
%! assert (mc.Hidden, false);
%! assert (isempty (mc.InferiorClasses));
%! assert ([mc.MethodList.Name], ['addlistener', 'listener', ...
%! 'notify', 'findobj', 'findprop', 'delete', 'isvalid', 'eq', ...
%! 'ne', 'lt', 'le', 'gt', 'ge', 'empty']);
%! assert (isempty (mc.PropertyList));
%! assert (mc.RestrictsSubclassing, false);
%! assert (isempty (mc.SuperclassList));

## Verify that "handle" has the correct methods
%!test
%! mc = ?handle;
%! meths = mc.MethodList;

#

#%!test <*62000>
#%! mc ?

## get/set tests

## three things are tested here:
## 1) get and set methods are called
## 2) get method is not recursively called
## 3) get method can call another (different) get method
%!test
%! obj = get_set_class ();
%! assert (obj.a, 2);  # a has a get method
%! obj.a = 100;  # a has a set method
%! assert (obj.a, 203);
%! assert (obj.b, 205);  # b has a get method

## value class copies shouldn't call set method
%!test
%! obj = get_set_class ();
%! obj2 = obj;
%! obj.b = 0;
%! assert (obj.a, 2);

## constructor should call set method
%!test
%! obj = get_set_class ();
%! assert (obj.c, 5);

## Bug #67197
%!error <cannot instantiate object for abstract class 'class_bug67197A'>
%! class_bug67197A ();

## Bug #67197
%!error <cannot instantiate object for abstract class 'class_bug67197B'>
%! class_bug67197B ();

## A method can be both Abstract and Static (bug #51377)
%!test <*51377>
%! assert (class_bug51377B.increment (1), 2);

%!test <*51377>
%! mc = ?class_bug51377A;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, 'increment'));
%! assert (m.Abstract, true);
%! assert (m.Static, true);
%! assert (mc.Abstract, true);

%!test <*51377>
%! mc = ?class_bug51377B;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, 'increment'));
%! assert (m.Abstract, false);
%! assert (m.Static, true);
%! assert (mc.Abstract, false);

%!test <*51377>
%! obj = class_bug51377D ();
%! assert (obj.increment (1), 3);

%!error <cannot instantiate object for abstract class 'class_bug51377A'>
%! class_bug51377A ();

%!error <cannot instantiate object for abstract class 'class_bug51377C'>
%! class_bug51377C ();

%!error <increment: cannot execute abstract method>
%! class_bug51377A.increment (1);

## Bug #60593
%!error <invalid attribute: attribute DefinitelyNotAnAttribute cannot be assigned in a classdef block>
%! class_bug60593A ();

## Bug #60593
%!error <invalid attribute: attribute DefinitelyNotAnAttribute cannot be assigned in a properties block>
%! class_bug60593B ();

## Bug #60593
%!error <invalid attribute: attribute DefinitelyNotAnAttribute cannot be assigned in a methods block>
%! class_bug60593C ();

## Bug #60489
%!error <duplicate method 'toto' in class 'class_bug60489'>
%! class_bug60489 ();

## Classdef folder tests (classdefs defined in @folders)

## Test if externally-defined classdef method is found and callable
%!test
%! obj = atfolder_class ();
%! assert (obj.external_method (), 'success');

## Test if externally-defined static method is callable
%!test
%! assert (atfolder_class.external_static_method (), 'success');

## Test if attributes Hidden and Access apply to external classdef method
## Technically, the other checks
%!error <method 'external_method_2' has private access and cannot be run in this context>
%! obj = atfolder_class ();
%! assert (methods (atfolder_class), {'atfolder_class'; 'external_method'; 'external_static_method'; 'unattached_method'});
%! obj.external_method_2 ();

## Test if externally-defined method is treated as a classdef method, even if
## the method signature is not in the classdef body.
%!test
%! obj = atfolder_class ();
%! assert (obj.unattached_method (), 'success');

## Test if externally-defined classdef method can override superclass method
%!test
%! obj = atfolder_subclass ();
%! assert (obj.external_method (), 'success from overriding method');

## Test if externally-defined static method can override superclass method

## External `get.a` and `set.a` methods are not possible
## TODO: make a better error message
%!error
%! obj = invalid_atfolder_class ();

## Defining an external class method and an internal class method with the same name should not be possible
%!error <invalid method: external method duplicate_method cannot be named the same as a classdef method>
%! obj = invalid_atfolder_class_2 ();
## Bug #67361
## Error on duplicate methods
%!error
%! obj = class_bug67361A ();

## Bug #55767
## Error if property has the same name as classdef
%!error <invalid property: cannot have the same name as the classdef itself>
%! obj = class_bug55767 ();

## Attributes should be validated and errors should be thrown on nonsensical
## values.  Attribute expressions should also not produce side-effects.

## An access attribute is read as written, so the non-sensical value `hidden`
## is refused without calling the function `hidden`.
%!error <invalid Access value 'hidden' for method 'class_bug61673A' in class 'class_bug61673A'>
%! obj = class_bug61673A ();

## class_access_fcn raises an error if anything calls it
%!error <invalid Access value 'class_access_fcn' for method 'test_method' in class 'class_access_fcn_name'>
%! obj = class_access_fcn_name ();

%!error <invalid SetAccess value given by an expression for property 'p' in class 'class_access_fcn_call'>
%! obj = class_access_fcn_call ();

%!error <invalid Access value given by an expression for method 'test_method' in class 'class_access_fcn_list'>
%! obj = class_access_fcn_list ();

## An access list naming an existing class is a valid value
%!test
%! obj = class_bug61673B ();
%! assert (class (obj), 'class_bug61673B');

%!error
%! obj = class_bug61673C ();

## Test semantics of HandleCompatible
%!test
%! mc = ?handle_subclass;
%! assert (mc.HandleCompatible, true);

## Test if classdef correctly errors when non-abstract property is overrided
%!error
%! obj = invalid_override_property_class;

## A subclass may declare a property of the same name as one private to a
## superclass.  An object keeps both values, and the code of each class reaches
## its own.
%!test
%! obj = class_private_property_sub ();
%! assert (obj.a, 3);
%! assert (get_super_a (obj), 1);
%! obj.a = 20;
%! obj = set_super_a (obj, 30);
%! assert (obj.a, 20);
%! assert (get_super_a (obj), 30);

## The private property of the superclass is not listed, and its qualified
## name is not a property name
%!test
%! mc = ?class_private_property_sub;
%! assert (numel (mc.PropertyList), 1);
%! assert (mc.PropertyList.DefiningClass.Name, 'class_private_property_sub');
%! obj = class_private_property_sub ();
%! assert (isprop (obj, 'a'));
%! assert (! isprop (obj, 'class_private_property_super.a'));

## An indexed assignment in a method of the superclass changes its own
## property, not the one of the subclass
%!test
%! obj = class_private_property_sub ();
%! obj.a = 20;
%! obj = set_super_a_elem (obj, 2, 7);
%! assert (get_super_a (obj), [1, 7]);
%! assert (obj.a, 20);

## struct returns both values, the private one under its name qualified by
## its defining class
%!test
%! obj = set_super_a (class_private_property_sub (), 30);
%! warning ('off', 'Octave:classdef-to-struct', 'local');
%! s = struct (obj);
%! assert (fieldnames (s), {'a'; 'class_private_property_super.a'});
%! assert (s.a, 3);
%! assert (s.('class_private_property_super.a'), 30);

## A property whose GetAccess is private and SetAccess immutable may be
## declared again too
%!test
%! obj = class_immutable_property_sub ();
%! assert (obj.a, 3);
%! assert (get_super_a (obj), 1);

## The superclass constructor sets its own immutable property
%!test
%! obj = class_immutable_property_sub (5);
%! assert (obj.a, 3);
%! assert (get_super_a (obj), 5);

## A handle object keeps both values too
%!test
%! obj = class_private_property_handle_sub ();
%! obj.a = 20;
%! set_super_a_elem (obj, 2, 7);
%! assert (get_super_a (obj), [1, 7]);
%! assert (obj.a, 20);

## The private property of a superclass in a namespace is qualified by the
## full name of its class
%!testif HAVE_ZLIB
%! obj = class_private_property_pkg_sub ();
%! obj.a = 20;
%! obj = set_super_a (obj, 30);
%! warning ('off', 'Octave:classdef-to-struct', 'local');
%! assert (fieldnames (struct (obj)),
%!         {'a'; 'pkg_private_property.base_class.a'});
%! savefile = tempname ();
%! unwind_protect
%!   save ('-v7', savefile, 'obj');
%!   S = load (savefile);
%!   assert (S.obj.a, 20);
%!   assert (get_super_a (S.obj), 30);
%! unwind_protect_cleanup
%!   delete ([savefile, '*']);
%! end_unwind_protect

## isequal compares both values
%!test
%! obj = class_private_property_sub ();
%! assert (isequal (obj, class_private_property_sub ()));
%! assert (! isequal (obj, set_super_a (obj, 30)));
%! obj2 = obj;
%! obj2.a = 20;
%! assert (! isequal (obj, obj2));

## save and load keep both values
%!testif HAVE_ZLIB
%! obj = class_private_property_sub ();
%! obj.a = 20;
%! obj = set_super_a (obj, 30);
%! file_format = {'-binary', '-text', '-v6', '-v7'};
%! for i_format = 1:numel (file_format)
%!   savefile = tempname ();
%!   unwind_protect
%!     save (file_format{i_format}, savefile, 'obj');
%!     S = load (savefile);
%!     assert (S.obj.a, 20);
%!     assert (get_super_a (S.obj), 30);
%!   unwind_protect_cleanup
%!     delete ([savefile, '*']);
%!   end_unwind_protect
%! endfor

## A private property does not implement an abstract one
%!error <a private property cannot implement the abstract property of superclass 'class_abstract_property_super'>
%! obj = class_private_abstract_sub ();

## The private property of a superclass is kept under its qualified name, even
## where no other property has its name, so it is not listed
%!test
%! obj = set_super_a (class_private_property_heir (), 30);
%! assert (get_super_a (obj), 30);
%! assert (numel ((?class_private_property_heir).PropertyList), 0);
%! assert (! isprop (obj, 'a'));
%! warning ('off', 'Octave:classdef-to-struct', 'local');
%! assert (fieldnames (struct (obj)), {'class_private_property_super.a'});

## A file that names the private property of a superclass by its plain name,
## as earlier versions of Octave wrote it, still loads
%!test
%! obj = set_super_a (class_private_property_heir (), 30);
%! savefile = tempname ();
%! unwind_protect
%!   save ('-text', savefile, 'obj');
%!   txt = fileread (savefile);
%!   txt = strrep (txt, '# name: class_private_property_super.a', '# name: a');
%!   fid = fopen (savefile, 'w');
%!   fputs (fid, txt);
%!   fclose (fid);
%!   S = load (savefile);
%!   assert (get_super_a (S.obj), 30);
%! unwind_protect_cleanup
%!   delete (savefile);
%! end_unwind_protect

## Private properties of the same name from two superclasses are both kept
%!test
%! obj = class_private_property_both ();
%! obj = set_super_a (obj, 30);
%! obj = set_other_a (obj, 40);
%! assert (get_super_a (obj), 30);
%! assert (get_other_a (obj), 40);
%! assert (numel ((?class_private_property_both).PropertyList), 0);
%! warning ('off', 'Octave:classdef-to-struct', 'local');
%! assert (fieldnames (struct (obj)), {'class_private_property_super.a';
%!                                     'class_private_property_other.a'});

%!testif HAVE_ZLIB
%! obj = class_private_property_both ();
%! obj = set_super_a (obj, 30);
%! obj = set_other_a (obj, 40);
%! savefile = tempname ();
%! unwind_protect
%!   save ('-v7', savefile, 'obj');
%!   S = load (savefile);
%!   assert (get_super_a (S.obj), 30);
%!   assert (get_other_a (S.obj), 40);
%! unwind_protect_cleanup
%!   delete ([savefile, '*']);
%! end_unwind_protect

## Access lists: the classes they name may call the methods and set the
## property, others may not
%!test
%! obj = class_access_list ();
%! assert (class_access_list_friend.call_secret (obj), 42);
%! assert (class_access_list_friend.call_secret_single (obj), 43);
%! obj = class_access_list_friend.set_value (obj, 3);
%! assert (obj.value, 3);

%!error <method 'secret' has class-restricted access and cannot be run in this context>
%! obj = class_access_list ();
%! secret (obj);

%!error <property 'value' has class-restricted access and cannot be set in this context>
%! obj = class_access_list ();
%! obj.value = 3;


## Calling 'methods (self)' in a method
%!test <*51659>
%! obj = class_bug51659 ();
%! assert (obj.test_method (), {'class_bug51659'; 'delete'; 'eq'; 'ge'; 'gt';
%!                             'le'; 'lt'; 'ne'; 'test_method'});

## Calling 'methods (obj)' in a constructor
%!test <*51659>
%! [obj, all_methods] = class_bug51659A ();
%! assert (all_methods, {'class_bug51659A'});

## Previous test, but with handle classes
%!test <*51659>
%! [obj, all_methods] = class_bug51659A_handle ();
%! assert (all_methods, {'class_bug51659A_handle'; 'delete'; 'eq'; 'ge'; 'gt';
%!                       'le'; 'lt'; 'ne'});

## Calling 'properties (obj)' in a constructor
%!test <*51659>
%! [obj, all_properties] = class_bug51659B ();
%! assert (all_properties, {'stub_property'});

## Previous test, but with handle classes
%!test <*51659>
%! [obj, all_properties] = class_bug51659B_handle ();
%! assert (all_properties, {'stub_property'});

## Calling 'methods (obj)' in a property assignment
%!test <*51659>
%! obj = class_bug51659C ();
%! assert (obj.all_methods, {'class_bug51659C'; 'stub_method'});

## Previous test, but with handle classes
%!test <*51659>
%! obj = class_bug51659C_handle ();
%! assert (obj.all_methods, {'class_bug51659C_handle'; 'delete'; 'eq'; 'ge';
%!                           'gt'; 'le'; 'lt'; 'ne'; 'stub_method'});

## Calling 'properties (obj)' in a property assignment
%!test <*51659>
%! obj = class_bug51659D ();
%! assert (obj.all_properties, {'all_properties'});

## Previous test, but with handle classes
%!test <*51659>
%! obj = class_bug51659D_handle ();
%! assert (obj.all_properties, {'all_properties'});

## General issues with atfolder classes
## 1) `methods` picks up every single .m file in an @folder
## 2) if a method signature doesn't have a method body, that is only discovered
## when the method is called -- should be found when the classdef is parsed
## 3) a function in an @folder without a corresponding function signature in the
## classdef is still a method of that classdef

%!xtest
%! mp = meta.package.fromName ('meta');
%! assert (class (mp.ClassList), 'meta.class');
%! assert (class (mp.Description), 'char');
%! assert (class (mp.DetailedDescription), 'char');
%! assert (class (mp.FunctionList), 'char');
%! assert (class (mp.InnerNamespaces), 'meta.package');
%! assert (class (mp.Name), 'char');
%! assert (class (mp.OuterNamespaces), 'meta.package');

%!test <*61843>
%! obj(2) = class_bug61843 ();
%! assert (obj(1).a.b, 1);
%! obj(1).a.b = 2;
%! assert (obj(1).a.b, 2);


%!test <*61843>
%! obj(2) = class_bug61843 ();
%! obj(1).a.b = struct ('c', 3);
%! assert (obj(1).a.b.c, 3);
%! obj(1).a.b = struct ('c', 4);
%! assert (obj(1).a.b.c, 4);

%!test <*61843>
%! obj(2) = class_bug61843 ();
%! obj(1).a.b = [struct('c', 2), struct('c', 3)];
%! assert (obj(1).a.b(1).c, 2);
%! assert (obj(1).a.b(2).c, 3);

## A method reached with dot syntax on an object array is called once with
## the whole array (bug #47755)
%!function a = bug47755_array ()
%!  a = [class_bug47755(1), class_bug47755(2), class_bug47755(3)];
%!endfunction

%!test <*47755>
%! a = bug47755_array ();
%! x = a.count;
%! assert (x, 3);

%!test <*47755>
%! a = bug47755_array ();
%! x = a.count ();
%! assert (x, 3);

%!test <*47755>
%! a = bug47755_array ();
%! x = a.add (7);
%! assert (x, [3, 7]);

%!test <*47755>
%! a = bug47755_array ();
%! [p, q] = a.two;
%! assert ([p, q], [3, 6]);

%!test <*47755>
%! a = bug47755_array ();
%! [p, q] = a.two ();
%! assert ([p, q], [3, 6]);

%!test <*47755>
%! a = bug47755_array ();
%! assert (evalc ("a.show"), "3");

%!test <*47755>
%! a = bug47755_array ();
%! assert (evalc ("a.show ()"), "3");

%!test <*47755>
%! a = bug47755_array ();
%! x = a.info.x;
%! assert (x, 3);

%!test <*47755>
%! a = bug47755_array ();
%! x = a.info ().x;
%! assert (x, 3);

%!test <*47755>
%! a = bug47755_array ();
%! x = a(2:3).count;
%! assert (x, 2);

%!test <*47755>
%! a = bug47755_array ();
%! x = a(2:3).count ();
%! assert (x, 2);

%!test <*47755>
%! a = bug47755_array ();
%! x = a(2).count;
%! assert (x, 1);

%!test <*47755>
%! a = bug47755_array ();
%! e = a([]);
%! x = e.count;
%! assert (x, 0);

%!test <*47755>
%! a = bug47755_array ();
%! e = a([]);
%! x = e.count ();
%! assert (x, 0);

%!test <*47755>
%! a = bug47755_array ();
%! x = a.plus100 (5);
%! assert (x, 105);

%!test <*47755>
%! a = bug47755_array ();
%! x = a.call_hidden ();
%! assert (x, 3);

%!test <*47755>
%! a = bug47755_array ();
%! assert ([a.v], [1, 2, 3]);

%!test <*47755>
%! b = [class_bug47755_sub(), class_bug47755_sub(), class_bug47755_sub()];
%! assert ([b.shared], [7, 7, 7]);
%! assert (shared (b), -3);

%!test <*47755>
%! c = [class_bug47755_subsref(), class_bug47755_subsref()];
%! assert (evalc ("x = c.count;"), "2.");
%! assert (x, 2);

%!error <method 'hidden' has private access>
%! a = bug47755_array ();
%! a.hidden;

%!error <called with too many inputs>
%! a = bug47755_array ();
%! x = a.count (2);

%!error <unknown method or property: nosuch>
%! a = bug47755_array ();
%! x = a.nosuch;

## Bug #59735
## Detect inheritance cycles and error out if present
## class_bug59735A < class_bug59735A
%!error <inheritance cycle detected>
%! obj = class_bug59735A ();

## class_bug59735A < class_bug59735A
## class_bug59735B < class_bug59735A
%!error <inheritance cycle detected>
%! obj = class_bug59735B ();

## class_bug59735C < class_bug59735D
## class_bug59735D < class_bug59735C
%!error <inheritance cycle detected>
%! obj = class_bug59735C ();

%!test <*56816>
%! obj = class_bug56816_old_style_class ();
%! assert (meth1 (obj), 0);
%! assert (meth2 (obj), 0);

%!test <*54941>
%! obj = class_bug54941 ();

## External methods of a class in a namespace, with no signature declared
%!test <*54941>
%! obj = pkg_bug54941.class_bug54941 ();
%! assert (obj.report_pi (), pi);
%! assert (report_pi (obj), pi);

%!test <*54941>
%! obj = pkg_bug54941.sub.class_bug54941 ();
%! assert (obj.report_pi (), pi);
%! assert (report_pi (obj), pi);

## Such a method reaches the private directory of its class folder, but not
## the private directory of the namespace
%!test <*54941>
%! obj = pkg_bug54941.class_bug54941 ();
%! assert (obj.report_class_private (), "class private");
%! assert (report_class_private (obj), "class private");
%!error <'ns_private_bug54941' undefined>
%! obj = pkg_bug54941.class_bug54941 ();
%! obj.report_ns_private ();

## An external method of a class in a namespace overloads a function
%!test <*64976>
%! obj = pkg_bug64976.class_bug64976 ();
%! assert (get (obj, "A"), 1);
%! assert (obj.get ("A"), 1);

## which reports an external method of a class in a namespace, with no
## signature declared, as a method of that class, even before it is first
## called (no test calls report_e)
%!test <*32088>
%! f = fullfile ("+pkg_bug54941", "@class_bug54941", "report_e.m");
%! w = which ("pkg_bug54941.class_bug54941.report_e");
%! assert (w(end-numel (f)+1:end), f);
%! [r, a] = which ("pkg_bug54941.class_bug54941.report_e", "-all");
%! assert (r, {w});
%! assert (a, {"pkg_bug54941.class_bug54941 method"});

## help reads the help text of an external method of a class in a namespace
## even before it is first called (no test calls report_documented)
%!test
%! [txt, fmt] = get_help_text ("pkg_bug54941.class_bug54941.report_documented");
%! assert (strtrim (txt), "Report the square root of two.");
%! assert (fmt, "plain text");

## which -all lists the methods of the same name of classes of the same name
## in different namespaces
%!test <*32088>
%! [~, a] = which ("report_pi", "-all");
%! assert (all (ismember ({"class_bug54941 method";
%!                         "pkg_bug54941.class_bug54941 method";
%!                         "pkg_bug54941.sub.class_bug54941 method"}, a)));

## which -all lists a method defined in the classdef file of each loaded
## class, and a member written as a dotted name or with '/' is that method
## alone
%!test <*32088>
%! obj = foo_value_class ();
%! obj2 = foo_handle_class ();
%! f = which ("foo_value_class");
%! f2 = which ("foo_handle_class");
%! [r, a] = which ("amount", "-all");
%! assert (sort (r), sort ({f; f2}));
%! assert (sort (a), {"foo_handle_class method"; "foo_value_class method"});
%! [r, a] = which ("foo_value_class.amount", "-all");
%! assert (r, {f});
%! assert (a, {"foo_value_class method"});
%! assert (which ("foo_value_class/amount", "-all"), {f});

## cellfun with classdef objects: the accelerated name 'numel' ignores an
## overloaded numel method, a function handle calls it
%!test <*53811>
%! assert (cellfun ('numel', {class_bug53811, class_bug53811}), [1, 1]);

%!test <*53811>
%! assert (cellfun (@numel, {class_bug53811, class_bug53811}), [6, 6]);

## Handle objects compare as the same object and are ordered by creation
%!test
%! h1 = handle_class ();
%! h2 = handle_class ();
%! h3 = h1;
%! assert (h1 == h3, true);
%! assert (h1 == h2, false);
%! assert (h1 != h3, false);
%! assert (h1 != h2, true);
%! assert (class (h1 == h2), 'logical');

%!test
%! h1 = handle_class ();
%! h2 = handle_class ();
%! h3 = h1;
%! assert ([h1 < h2, h2 < h1, h1 < h3], [true, false, false]);
%! assert ([h1 <= h2, h2 <= h1, h1 <= h3], [true, false, true]);
%! assert ([h1 > h2, h2 > h1, h1 > h3], [false, true, false]);
%! assert ([h1 >= h2, h2 >= h1, h1 >= h3], [false, true, true]);
%! assert ([eq(h1, h3), ne(h1, h2), lt(h1, h2), ge(h2, h1)], true (1, 4));

## A scalar compares with every element; arrays must have the same size
%!test
%! h1 = handle_class ();
%! h2 = handle_class ();
%! assert ([h1, h2] == h1, [true, false]);
%! assert (h2 >= [h1, h2], [true, true]);
%! assert ([h1, h2] < [h2, h1], [true, false]);

%!error <operator ==: nonconformant arguments \(op1 is 2x1, op2 is 1x2\)>
%! h1 = handle_class ();
%! h2 = handle_class ();
%! [h1; h2] == [h1, h2];

## A handle equals nothing that is not the same handle object
%!test
%! h = handle_class ();
%! assert (h == 1, false);
%! assert (h != 1, true);
%! assert (h < 1, false);
%! assert (size (h == []), [0, 0]);
%! assert (h == handle_subclass (), false);
%! s = handle_subclass ();
%! t = s;
%! assert (s == t, true);

## A class's own eq replaces only the eq of handle
%!test
%! assert (handle_custom_eq () == handle_custom_eq (), 7);
%! assert (handle_custom_eq () != handle_custom_eq (), true);

%!test
%! mc = ?handle;
%! names = {mc.MethodList.Name};
%! assert (all (ismember ({'eq', 'ne', 'lt', 'le', 'gt', 'ge'}, names)));

## A class that declares no constructor lists an implicit one
%!test
%! mc = ?handle_class;
%! ctor = mc.MethodList(strcmp ({mc.MethodList.Name}, 'handle_class'));
%! assert (numel (ctor), 1);
%! assert (ctor.Access, 'public');
%! assert (ctor.Static, false);
%! assert (ctor.Hidden, false);
%! cls = ctor.DefiningClass;
%! assert (cls.Name, 'handle_class');

%!test
%! mc = ?class_methods_ctor_private;
%! ctor = mc.MethodList(strcmp ({mc.MethodList.Name},
%!                              'class_methods_ctor_private'));
%! assert (ctor.Access, 'private');

## methods lists the constructor unless it is private or hidden
%!assert (methods ('class_methods_abstract'), {'class_methods_abstract'; 'foo'})
%!assert (methods ('class_methods_ctor_private'), {'foo'})
%!assert (methods ('class_methods_ctor_hidden'), {'foo'})

## methods returns the methods inherited from handle but prints them apart
%!assert (methods ('handle_subclass'),
%!        {'delete'; 'eq'; 'ge'; 'gt'; 'handle_subclass'; 'le'; 'lt'; 'ne'})

%!test
%! str = evalc ("methods ('handle_subclass')");
%! assert (strfind (str, 'Methods of handle_subclass inherited from handle.'));
%! assert (isempty (strfind (str, 'delete')));

## A negated attribute, written ~Name or !Name, is false
%!test
%! mc = ?class_negated_attribute;
%! assert (mc.Hidden, false);

%!test
%! mc = ?class_negated_attribute;
%! assert (mc.PropertyList.Hidden, false);

%!test
%! mc = ?class_negated_attribute;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, 'f'));
%! assert (m.Hidden, false);

%!test
%! obj = class_negated_attribute ();
%! assert (properties (obj), {'p'});

%!test
%! mc = ?class_negated_static;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, 'f'));
%! assert (m.Static, false);

%!test
%! mc = ?class_negated_static;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, 'g'));
%! assert (m.Static, false);

%!test
%! mc = ?class_negated_property;
%! assert (mc.Sealed, false);

%!test
%! mc = ?class_negated_property;
%! assert (mc.PropertyList.Constant, false);

%!test
%! mc = ?class_negated_property;
%! assert (mc.PropertyList.Dependent, false);

%!test
%! obj = class_negated_property ();
%! obj.p = 3;
%! assert (obj.p, 3);

%!error <invalid Access value of type 'bool' for method 'f' in class 'class_negated_access'>
%! obj = class_negated_access ();

## An object assigned into an array of another class is converted by its
## method named after the class of the array.
%!test <*61676>
%! a = 1:5;
%! a(4) = class_bug61676 (2);
%! assert (a, [1, 2, 3, 2.5, 5]);

%!test <*61676>
%! a = 1:5;
%! a(2:3) = class_bug61676 (2);
%! assert (a, [1, 2.5, 2.5, 4, 5]);

%!test <*61676>
%! a = 1:5;
%! a(2:3) = [class_bug61676(1), class_bug61676(2)];
%! assert (a, [1, 1.5, 2.5, 4, 5]);

%!test <*61676>
%! a = int8 (1:5);
%! a(4) = class_bug61676 ();
%! assert (a, int8 ([1, 2, 3, -7, 5]));

%!test <*61676>
%! a = "abcde";
%! a(4) = class_bug61676 ();
%! assert (a, "abc#e");

%!test <*61676>
%! a = false (1, 5);
%! a(4) = class_bug61676 ();
%! assert (a, logical ([0, 0, 0, 1, 0]));

%!test <*61676>
%! a = sparse (1:5);
%! a(4) = class_bug61676 (2);
%! assert (a, sparse ([1, 2, 3, 2.5, 5]));

%!test <*61676>
%! a = [];
%! a(3) = class_bug61676 (4);
%! assert (a, [0, 0, 4.5]);

%!test <*61676>
%! s.x = 1:5;
%! s.x(4) = class_bug61676 (2);
%! assert (s.x, [1, 2, 3, 2.5, 5]);

%!error <value of class 'class_bug61676' is not convertible to 'single'>
%! a = single (1:5);
%! a(4) = class_bug61676 ();

%!error <value of class 'value_class' is not convertible to 'double'>
%! a = 1:5;
%! a(4) = value_class ();

%!error <value of class 'class_bug61676' is not convertible to 'uint8'>
%! a = uint8 (1:5);
%! a(4) = class_bug61676 ();

%!error <conversion from class_bug61676 to int16 failed>
%! a = int16 (1:5);
%! a(4) = class_bug61676 ();

## A value assigned into an array of objects of another class is converted by
## its method named after that class, or else by the constructor of the class.
%!test <*61676>
%! a = class_bug61676 (1);
%! a(2) = 5;
%! assert (class (a), "class_bug61676");
%! assert ([a.v], [1, 5]);

%!test <*61676>
%! a = class_bug61676 (1);
%! a(2:3) = [5, 6];
%! assert ({a.v}, {1, [5, 6], [5, 6]});

%!test <*61676>
%! a = class_bug61676 (1);
%! a(3) = 5;
%! assert ([a.v], [1, 0, 5]);

%!test <*61676>
%! a = class_bug61676 (1);
%! a(2) = int8 (5);
%! assert (a(2).v, int8 (5));

%!test <*61676>
%! a = class_bug61676 (1);
%! a(2) = class_bug61676_src ();
%! assert ([a.v], [1, 99]);

%!test <*61676>
%! a = class_bug61676 (1);
%! a(2) = value_class ();
%! assert (class (a(2).v), "value_class");

%!test <*61676>
%! a = class_bug61676_handle (1);
%! a(2) = 5;
%! assert (class (a), "class_bug61676_handle");
%! assert ([a.v], [1, 5]);

## The conversion is called once with the whole value, and its result is
## assigned by the usual rules: one object fills every indexed element, and an
## object array of matching size is assigned element by element.
%!test <*61676>
%! a = class_bug61676 (1);
%! a(2:3) = [class_bug61676_src(1), class_bug61676_src(2)];
%! assert ({a.v}, {1, [1, 2], [1, 2]});

%!test <*61676>
%! a = class_bug61676_array (0);
%! a(2:3) = [5, 6];
%! assert ([a.v], [0, 5, 6]);

%!test <*61676>
%! a = class_bug61676_handle (1);
%! a(2:3) = 5;
%! a(2).v = 9;
%! assert (a(3).v, 9);

## Only a literal [] or '' deletes elements; any other empty value is
## converted like any other value.
%!test <*61676>
%! a = [class_bug61676(1), class_bug61676(2)];
%! a(2) = [];
%! assert (size (a), [1, 1]);

%!test <*61676>
%! a = [class_bug61676(1), class_bug61676(2)];
%! a(2) = '';
%! assert (size (a), [1, 1]);

%!test <*61676>
%! a = [class_bug61676(1), class_bug61676(2)];
%! x = [];
%! a(2) = x;
%! assert (size (a), [1, 2]);
%! assert (a(2).v, []);

%!test <*61676>
%! a = [class_bug61676(1), class_bug61676(2)];
%! a(2) = zeros (1, 0);
%! assert (size (a), [1, 2]);
%! assert (a(2).v, zeros (1, 0));

%!test <*61676>
%! a = [class_bug61676(1), class_bug61676(2)];
%! a(2) = {};
%! assert (size (a), [1, 2]);
%! assert (a(2).v, {});

%!error <value of class 'double' is not convertible to 'value_class'>
%! a = value_class ();
%! a(2) = 5;

%!error <value of class 'class_bug61676_src' is not convertible to>
%! a = class_bug61676_handle (1);
%! a(2) = class_bug61676_src ();

## The display of an object gives the size that the size function returns,
## and the size only when it is not 1x1, as in Matlab.
%!test
%! obj = class_display_plain ();
%! txt = evalc ("obj");
%! assert (! isempty (strfind (txt, "  class_display_plain with properties:")));
%! assert (! isempty (strfind (txt, "P: 1")));

%!test
%! obj = class_display_noprops ();
%! txt = evalc ("obj");
%! hdr = "  class_display_noprops with no properties.";
%! assert (! isempty (strfind (txt, hdr)));

%!test
%! obj = [class_display_plain(), class_display_plain()];
%! txt = evalc ("obj");
%! hdr = "  1x2 class_display_plain array with properties:";
%! assert (! isempty (strfind (txt, hdr)));

%!test
%! obj = [class_display_noprops(), class_display_noprops()];
%! txt = evalc ("obj");
%! hdr = "  1x2 class_display_noprops array with no properties.";
%! assert (! isempty (strfind (txt, hdr)));

%!test
%! obj = class_display_noprops ();
%! obj(1) = [];
%! txt = evalc ("obj");
%! hdr = "  1x0 class_display_noprops array with no properties.";
%! assert (! isempty (strfind (txt, hdr)));

## A scalar object whose size method gives another size is shown with that
## size, and with its property values.
%!test
%! obj = class_display_size ();
%! txt = evalc ("obj");
%! hdr = "  2x3 class_display_size array with properties:";
%! assert (! isempty (strfind (txt, hdr)));
%! assert (! isempty (strfind (txt, "P: 1")));

## The short form of an object, as a property value, gives the same size.
%!test
%! obj = class_display_holder ();
%! txt = evalc ("obj");
%! assert (! isempty (strfind (txt, "A: [1x1 class_display_noprops]")));
%! assert (! isempty (strfind (txt, "B: [1x2 class_display_noprops]")));
%! assert (! isempty (strfind (txt, "S: [2x3 class_display_size]")));

## inputname in a method called with dot syntax names the object only when it
## is a variable, and the other arguments as in a function call (bug #56883)
%!test <*56883>
%! obj = class_bug56883 ();
%! y = 3;  z = 4;
%! assert (obj.method_names (y), {"obj", "y"});
%! assert (obj.method_names (y, z), {"obj", "y", "z"});
%! assert (obj.method_names (), {"obj"});
%! assert (obj.method_names (y + 1), {"obj", ""});

%!test <*56883>
%! obj = class_bug56883 ();
%! y = 3;
%! s.obj = obj;
%! c = {obj};
%! arr = [obj, obj];
%! assert (s.obj.method_names (y), {"", "y"});
%! assert (c{1}.method_names (y), {"", "y"});
%! assert (arr(2).method_names (y), {"", "y"});
%! assert (class_bug56883 ().method_names (y), {"", "y"});

%!test <*56883>
%! obj = class_bug56883 ();
%! y = 3;  z = 4;
%! assert (method_names (obj, y), {"obj", "y"});
%! assert (class_bug56883.static_names (y, z), {"y", "z"});
%! assert (obj.static_names (y, z), {"y", "z"});

## Every class has a hidden static method empty, which creates an empty array
## of the class without calling its constructor.
%!test
%! x = class_empty_plain.empty ();
%! assert (class (x), "class_empty_plain");
%! assert (size (x), [0, 0]);

%!assert (size (class_empty_plain.empty), [0, 0])
%!assert (size (class_empty_plain.empty (0)), [0, 0])
%!assert (size (class_empty_plain.empty (0, 3)), [0, 3])
%!assert (size (class_empty_plain.empty (0, 3, 2)), [0, 3, 2])
%!assert (size (class_empty_plain.empty (2, 3, 0)), [2, 3, 0])
%!assert (size (class_empty_plain.empty ([0, 3])), [0, 3])
%!assert (size (class_empty_plain.empty ([0, 3, 2])), [0, 3, 2])
%!assert (size (class_empty_plain.empty (0, 3, 0, 1)), [0, 3, 0])
%!assert (size (class_empty_plain.empty (-1, 3)), [0, 3])
%!assert (size (class_empty_plain.empty (-0.5, 3)), [0, 3])
%!assert (size (class_empty_plain.empty (0, -1)), [0, 0])
%!assert (size (class_empty_plain.empty (int8 (0), 3)), [0, 3])
%!assert (size (class_empty_plain.empty (single (0), 3)), [0, 3])
%!assert (size (class_empty_plain.empty (true, 0)), [1, 0])
%!assert (size (class_empty_plain.empty ([])), [0, 0])
%!assert (size (class_empty_plain.empty (zeros (1, 0))), [0, 0])
%!assert (size (class_empty_plain.empty (0, [])), [0, 0])

%!error <empty: at least one dimension must be zero>
%! class_empty_plain.empty (3);
%!error <empty: at least one dimension must be zero>
%! class_empty_plain.empty ([2, 3]);
%!error <empty: size inputs must be integers>
%! class_empty_plain.empty (0.5, 3);
%!error <empty: size inputs must be integers>
%! class_empty_plain.empty (0, 2.5);
%!error <empty: NaN and Inf are not allowed>
%! class_empty_plain.empty (0, Inf);
%!error <empty: NaN and Inf are not allowed>
%! class_empty_plain.empty (0, NaN);
%!error <empty: value must be numeric or logical>
%! class_empty_plain.empty ("a");
%!error <empty: value must be numeric or logical>
%! class_empty_plain.empty ({0});
%!error <empty: size inputs must be scalars>
%! class_empty_plain.empty (0, [1, 2]);
%!error <empty: size inputs must be scalars>
%! class_empty_plain.empty ([0, 1], 2);
%!error <empty: size must be a vector>
%! class_empty_plain.empty (magic (3));
%!error <empty: size inputs must be real>
%! class_empty_plain.empty (0, 1i);

## No constructor is called, and handle classes and subclasses work.
%!test
%! x = class_empty_ctor.empty (0, 2);
%! assert (class (x), "class_empty_ctor");
%! assert (size (x), [0, 2]);

%!test
%! x = class_empty_handle.empty ();
%! assert (class (x), "class_empty_handle");
%! assert (size (x), [0, 0]);

%!test
%! x = class_empty_sub.empty (0, 2);
%! assert (class (x), "class_empty_sub");
%! assert (size (x), [0, 2]);

%!test
%! x = class_empty_multi.empty (0, 2);
%! assert (class (x), "class_empty_multi");
%! assert (size (x), [0, 2]);

## An abstract class refuses to create the array.  handle, also abstract,
## has the method too.
%!error <cannot instantiate object for abstract class 'class_empty_abstract'>
%! class_empty_abstract.empty ();

%!test
%! mc = ?handle;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, "empty"));
%! assert (numel (m), 1);
%! assert (m.DefiningClass.Name, "handle");

## The method can be called through an object and a function handle.
%!test
%! obj = class_empty_plain ();
%! x = obj.empty (0, 4);
%! assert (class (x), "class_empty_plain");
%! assert (size (x), [0, 4]);

%!test
%! f = @class_empty_plain.empty;
%! x = f (0, 2);
%! assert (class (x), "class_empty_plain");
%! assert (size (x), [0, 2]);

## The method is hidden from methods and ismethod, but listed in MethodList,
## each class defining its own.
%!assert (any (strcmp (methods ("class_empty_plain"), "empty")), false)
%!assert (ismethod ("class_empty_plain", "empty"), false)

%!test
%! mc = ?class_empty_sub;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, "empty"));
%! assert (numel (m), 1);
%! assert (m.Static, true);
%! assert (m.Hidden, true);
%! assert (m.Access, "public");
%! assert (m.DefiningClass.Name, "class_empty_sub");

## A method empty written for the class, or inherited, takes precedence.
%!assert (class_empty_own.empty (0, 3), 42)
%!assert (class_empty_own_sub.empty (), 42)

## A property named empty coexists with the method: the class name reaches
## the method, unless the property is constant, and an object the property.
%!test
%! x = class_empty_vprop.empty (0, 3);
%! assert (class (x), "class_empty_vprop");
%! assert (size (x), [0, 3]);
%! obj = class_empty_vprop ();
%! assert (obj.empty, []);

%!test
%! x = class_empty_hprop.empty (0, 3);
%! assert (class (x), "class_empty_hprop");
%! assert (size (x), [0, 3]);
%! obj = class_empty_hprop ();
%! assert (obj.empty, []);

%!test
%! x = class_empty_sub_hprop.empty ();
%! assert (class (x), "class_empty_sub_hprop");
%! assert (size (x), [0, 0]);

%!test
%! mc = ?class_empty_hprop;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, "empty"));
%! assert (m.DefiningClass.Name, "class_empty_hprop");

%!assert (class_empty_cprop.empty, 7)

%!test
%! obj = class_empty_cprop ();
%! assert (obj.empty, 7);

%!test
%! mc = ?class_empty_cprop;
%! m = mc.MethodList(strcmp ({mc.MethodList.Name}, "empty"));
%! assert (m.DefiningClass.Name, "class_empty_cprop");

## The empty array grows and concatenates as an array of the class.
%!test
%! x = class_empty_plain.empty (0, 3);
%! x(2) = class_empty_plain ();
%! assert (class (x), "class_empty_plain");
%! assert (size (x), [1, 2]);

%!test
%! x = [class_empty_plain.empty(), class_empty_plain()];
%! assert (class (x), "class_empty_plain");
%! assert (size (x), [1, 1]);

## The colon operator is an error for a class without a colon method.
%!error <colon method not defined for class foo_value_class> 1:foo_value_class ()
%!error <colon method not defined for class foo_value_class> foo_value_class ():5
%!error <colon method not defined for class foo_value_class>
%! 1:2:foo_value_class ();
%!error <colon method not defined for class foo_value_class>
%! colon (1, foo_value_class ());

## The printf family converts each element of an object with the char method
## of its class for %s, which must return a row of characters, and rejects an
## object for any other conversion, even one with a double method.
%!assert (sprintf ("%s", class_bug61676 ()), "#")
%!assert (sprintf ("%s|", [class_bug61676(1), class_bug61676(2)]), "#|#|")
%!assert (sprintf ("%3s|%-3s|", class_bug61676 (), class_bug61676 ()),
%!        "  #|#  |")
%!assert (sprintf ("[%s]", class_bug61676.empty ()), "[]")
%!error <Hash: #> error ("Hash: %s", class_bug61676 ())
%!error <sprintf: conversion to text from class_display_plain is not possible>
%! sprintf ("%s", class_display_plain ());
%!error <sprintf: conversion to text from class_char_result is not possible>
%! sprintf ("%s", class_char_result ({["ab"; "cd"]}));
%!error <sprintf: conversion to text from class_char_result is not possible>
%! sprintf ("%s", class_char_result ({65}));
%!error <sprintf: conversion to text from class_char_result is not possible>
%! sprintf ("%s", class_char_result ({}));
%!error <sprintf: conversion to number from class_bug61676 is not possible>
%! sprintf ("%d", class_bug61676 ());
%!error <fprintf: conversion to number from class_bug61676 is not possible>
%! fprintf ("%f", class_bug61676 ());
%!error <sprintf: unable to convert class_bug61676 element to one character>
%! sprintf ("%c", class_bug61676 ());

## feval of a name with dots calls a static method of a class, in a namespace
## or not, as an index expression would, and nothing else
%!assert <*62001> (feval ("foo_static_method_constant_property.radians_per_cycle"),
%!                 2*pi)
%!assert <*62001> (feval ("class_bug62001.ls"), 1)
%!assert <*62001> (feval ("pkg_bug62001.class_ns_bug62001.twice", [1, 2]),
%!                 [2, 4])
%!error <method 'cosine' is not static>
%! feval ("foo_static_method_constant_property.cosine",
%!        foo_static_method_constant_property (10), 0.1);
%!error <meta.class: method 'hidden' has private access and cannot be run in this context>
%! feval ("class_bug62001.hidden");
%!error <no such method or property 'nosuch'> feval ("class_bug62001.nosuch")
%!error <feval: function 'no_such_namespace_bug62001.ls' not found>
%! feval ("no_such_namespace_bug62001.ls");
%!error <feval: function 'obj.radians_per_cycle' not found>
%! obj = foo_static_method_constant_property ();
%! feval ("obj.radians_per_cycle");

## A function handle made from a name with dots also accepts an object
%!test <*62001>
%! obj = foo_static_method_constant_property ();
%! f = str2func ("obj.radians_per_cycle");
%! assert (f (), 2*pi);
%!test <*62001>
%! f = str2func ("pkg_bug62001.class_ns_bug62001.twice");
%! assert (f (21), 42);
%!error <invalid function handle, unable to find function for @no_such_namespace_bug62001.ls>
%! f = str2func ("no_such_namespace_bug62001.ls");
%! f ();

## An object as a condition or an operand of && and || is converted by the
## logical method of its class, its own or inherited
%!function r = __if_branch__ (obj)
%!  if (obj)
%!    r = "true";
%!  else
%!    r = "false";
%!  endif
%!endfunction
%!assert <*69085> (__if_branch__ (class_logical_result (true)), "true")
%!assert <*69085> (__if_branch__ (class_logical_result (false)), "false")
%!assert <*69085> (__if_branch__ (class_logical_result_sub (true)), "true")
%!test <*69085>
%! obj = class_logical_result (true);
%! n = 0;
%! while (obj)
%!   n += 1;
%!   obj.val = (n < 3);
%! endwhile
%! assert (n, 3);
%!test <*69085>
%! obj = class_logical_result (false);
%! n = 0;
%! do
%!   n += 1;
%!   obj.val = (n == 3);
%!   if (n > 3)
%!     break;
%!   endif
%! until (obj)
%! assert (n, 3);
%!assert <*69085> (class_logical_result (true) && true, true)
%!assert <*69085> (true && class_logical_result (true), true)
%!assert <*69085> (class_logical_result (false) && true, false)
%!assert <*69085> (class_logical_result (true) || false, true)
%!assert <*69085> (false || class_logical_result (false), false)

## An array counts as true when it is not empty and all its elements are true
%!assert <*69085> (__if_branch__ (class_logical_result ([true, true])), "true")
%!assert <*69085> (__if_branch__ (class_logical_result ([true, false])), "false")
%!assert <*69085> (__if_branch__ (class_logical_result (logical ([]))), "false")
%!test <*69085>
%! a = class_logical_result (true);
%! b = class_logical_result (false);
%! assert (__if_branch__ ([a, a]), "true");
%! assert (__if_branch__ ([a, b]), "false");
%! assert ([a, a] && true, true);

## An operand that does not decide the result is not converted
%!assert <*69085> (false && class_display_plain (), false)
%!assert <*69085> (true || class_display_plain (), true)

## No logical method, one that cannot be accessed, or a result of another class
## (bug #69085)
%!error <invalid conversion from class_display_plain object to logical value>
%! __if_branch__ (class_display_plain ());
%!error <invalid conversion from class_display_plain object to logical value>
%! while (class_display_plain ())
%!   break;
%! endwhile
%!error <invalid conversion from class_display_plain object to logical value>
%! class_display_plain () && true;
%!error <invalid conversion from class_display_plain object to logical value>
%! false || class_display_plain ();
%!error <invalid conversion from containers.Map object to logical value>
%! __if_branch__ (containers.Map ());
%!error <invalid conversion from class_logical_private object to logical value>
%! __if_branch__ (class_logical_private ());
%!error <invalid conversion from class_logical_result object to logical value>
%! __if_branch__ (class_logical_result (5));
%!error <invalid conversion from class_logical_result object to logical value>
%! __if_branch__ (class_logical_result (class_logical_result (true)));

## An error in the logical method is reported as it is (bug #69085)
%!error <vertical dimensions mismatch|horizontal dimensions mismatch>
%! a = class_logical_result (true);
%! b = class_logical_result ([true; true]);
%! __if_branch__ ([a, b]);
