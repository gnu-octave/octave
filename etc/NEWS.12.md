Summary of important user-visible changes for version 12 (yyyy-mm-dd):
---------------------------------------------------------------------

### General improvements

* The size of `classdef` objects is now reported by `who` (bug #55810).  A
  value class's byte size is calculated by summing up the byte size of all its
  properties.  A handle class's byte size is calculated by getting the size of
  the machine word on the users computer (most likely 4 or 8 bytes).

* The constructors of `classdef` classes now support returning more than one
  output argument.  The first output argument must be the constructed object.

* Methods of a `classdef` class may now be defined in separate files inside
  the class @-folder, and `classdef` classes may be defined inside packages
  and nested packages (bug #62000).

* Assigning to part of a `classdef` property, such as `obj.p(:,:,k) = x`, no
  longer copies the whole value of the property when the property has no get
  or set method, so it no longer slows down as the property grows (bug #65060).

* A declaration such as `b double` in a `classdef` properties block or in a
  function arguments block is now parsed as a name followed by a class, as in
  Matlab, instead of as a command, which was a syntax error (bug #64739).
  The class may be named in full when it belongs to a namespace, as in
  `m containers.Map`.
  In a `classdef` properties block the declared class, size and validation
  functions are now enforced, as in Matlab: an assigned value is converted to
  the class, given the size, and checked by the validation functions, and a
  property declared without a default value starts with one of its class and
  size.  A loaded value that the property no longer accepts is replaced by its
  default value, with a warning.  A property declared with a class that Octave
  does not have, such as `string`, makes its class unusable until that class
  is available.  In a function arguments block they are not yet enforced, and
  default values are not yet applied.

* Classdef objects are now saved and loaded as true class objects, rather than
  converting to a `struct` which did not preserve the object exactly.  The
  Octave formats `-text` and `-binary`, as well as the Matlab formats `-v6` and
  `-v7`, are supported.

* Broadcasting a sparse matrix with a row or column when using `.*` and `./` no
  longer creates a temporary full matrix.  This fixes out-of-memory errors when
  large sparse matrices are broadcast and speeds up operations by ~12X.
  `bsxfun` with a sparse operand and a built-in operator now returns what the
  operator returns, which for `@times` is sparse instead of full (bug #63281).

* The elementwise power `.^` with a sparse operand now broadcasts, as do `max`
  and `min` with two sparse operands.  The power of a sparse matrix with a
  matrix no longer gives 1 for every zero of the base:
  `sparse ([0, 2]) .^ [1, 1]` now returns `[0, 2]` (bug #57909, bug #60846).

* The function `jsonencode` now encodes classdef objects as in Matlab (bug
  #69144).  Only the properties that can be read publicly and are not hidden are
  written, where previously private properties were written as well.  A
  `jsonencode` method of a class is also called for objects in cell arrays,
  structs, and properties of other objects.  Object arrays are encoded as JSON
  arrays, and members of enumeration classes as their names.  An object that
  contains itself is an error, instead of a crash.  More than 1000 nested
  objects and a `containers.Map` object with numeric keys are errors as well.

* The bitwise functions `bitand`, `bitor`, `bitxor`, `bitshift`, `bitcmp`,
  `bitget`, and `bitset` now accept an optional integer class name that
  specifies how to interpret the input bits (bug #68061).  For example,
  `bitshift (-10, -1, "int8")` returns the double value `-5`.  Without an
  assumed type or an integer data operand, Octave treats double data as
  `uint64`.  Values must be nonnegative integers less than `2^64`.

* These functions no longer accept `single` arguments.  Convert them to
  `double` before calling a bitwise function.

* The bitwise functions now broadcast arrays of compatible sizes.  For example,
  `bitget ([1; 2; 4], 1:3)` returns a 3-by-3 identity matrix.  Empty shift
  counts are also accepted, so `bitshift (1, [])` returns `[]`.

* `bitget` now returns zeros and ones of the same class as its first input.
  Code that uses the result for logical indexing should convert it explicitly,
  as in `x(logical (bitget (flags, 1)))`.

* For double inputs, `bitget` and `bitset` now accept bit positions 1 through
  64 by default.  For example, `bitget (2^60, 61)` returns `1`, and
  `bitset (0, 64)` returns `2^63`.

* For double inputs, `bitshift` and `bitcmp` now use 64 bits by default, up
  from 53.  For example, `bitshift (1, 60)` now returns `2^60`, and
  `bitshift (2^60, -60)` returns `1`.  To retain the previous width, use
  `bitshift (A, K, 53)` or `bitcmp (A, 53)`.

* Above `flintmax`, rounding can change the low bits of a double result.
  For example, `bitcmp (34)` rounds to `2^64`, which is outside the input
  range.  Use `bitcmp (uint64 (34))` to retain the exact integer result.

* With an explicit width of N bits, `bitshift` and `bitcmp` keep only the
  lowest N bits of the result, even for signed integers.  For example,
  `bitshift (int8 (-1), 0, 4)` now returns `int8 (15)`.

* `interp1` accepts the method `"makima"`, modified Akima cubic Hermite
  interpolation, through the new function `makima`.  As with the other methods,
  points outside the data are `NA` unless `"extrap"` is given (bug #60965).

* The function `which` now accepts the `"-all"` option, which reports every
  definition of a name that is reachable rather than only the one that would be
  used (bug #32088).  The class methods it lists include those in class folders
  inside namespaces and those defined in loaded `classdef` files.  With the
  option the result is always a cell array of strings, and an optional second
  output returns the annotation shown beside each entry.  `which FILE>NAME`
  reports the local function `NAME` of `FILE`, or else what `NAME` resolves to.
  Matlab accepts several names together with the option and silently reports
  only the first; Octave reports the first as well, but warns that the others
  were ignored (`Octave:which:ignoring-extra-names`).

* The function `max_recursion_depth` is now an alias for `max_stack_depth`.
  The limit on recursion has increased from 256 to the `max_stack_depth` of
  1024.  The documentation has been re-written to be clearer.

* Function `dlmread` has been re-coded for performance and is 3x faster than
  before.

* The functions `isequal` and `isequaln` are now built-in functions
  (bug #68121).  They are about 10x faster than before for small inputs, and
  hundreds of times faster for cell arrays and struct arrays with many
  elements.  `isequaln` no longer expands sparse matrices to full ones, which
  ran out of memory for large dimensions, and it now accepts Java objects.
  Comparing an integer array with a sparse matrix is no longer an error.

* `save` cannot save Java objects.  A variable holding a Java object is now
  skipped with a warning, and a Java object held by a struct, cell, or
  `classdef` object is saved as `[]` with a warning, as Matlab does with
  objects that it cannot save.  The warning ID is
  "Octave:save:java-unsupported" if disabling the warning is desired.
  Previously, `save` wrote an entry that loaded as an empty Java object, and a
  Java object aborted a save to a MAT-file.  `load` reads the entries of files
  written by earlier versions as `[]`, with a warning.  The warning ID is
  "Octave:load:java-unsupported" if disabling the warning is desired.

* Parse errors now name an unexpected character that is not ASCII, along with
  its Unicode code point.  The caret that marks the position of the error is
  also aligned correctly when such characters precede it on the line.

* Parse errors in a string of several lines passed to `eval` now show the line
  with the error and a caret, exactly as for code typed at the prompt.  Code
  that compares the text of parse error messages may need to be updated.

* `echo` now displays the body of functions defined at the prompt, where it
  previously displayed empty lines.

### Graphical User Interface

* The GUI now uses a new terminal widget in the Command Window by default if
  Octave was built with QScintilla.  The new terminal performs much better
  across platforms (Linux, Windows, MacOS).  Start Octave with
  `--gui --legacy-terminal` to use the previous terminal widget.

* When opening a file from the Find Files dialog, all occurrences of the search
  text are highlighted in the editor.

### Graphics backend

* The FLTK graphics toolkit has been removed.  The Qt graphics toolkit is the
  supported OpenGL-based graphics backend.

### Matlab compatibility

* Sparse matrices can only be 2-dimensional.  Octave now throws an error if the
  input to `sparse` is an N-dimensional array.  An error is also thrown if an
  N-dimensional indexing operation of a sparse matrix is attempted.  Both
  behaviors are Matlab-compatible.

* Integers can now be compared with complex numbers using `==` and `!=`, as in
  Matlab.  They are equal when the imaginary part is zero and the real part
  equals the integer.  The other comparison operators, and any arithmetic
  between integers and complex numbers, remain errors.

* The function `ismember` now supports the `"legacy"` option for determining
  which index position to return when there are multiple matches.  The default
  behavior is now to return the first instance.  The legacy option returns the
  location of the last instance instead, and was the default behavior in
  previous Octave versions and in Matlab release R2012b and earlier.

* The optional second output of `linsolve` now returns the rank of the input
  matrix if it is rectangular.  Octave no longer emits a warning when it finds
  a singular matrix if the second output has been requested.

* The functions `copyfile` and `movefile` will now create as many intermediate
  folders as required when the second argument `f2` is a folder which does not
  exist.  For example: `copyfile ('folderA', 'folderB/folderC/folderD')`.

* Calling the `error` function with empty input of numeric type such as `[]`
  does not emit an error nor perform any action (it is a NOP).

* The Matlab limit `namelengthmax` on the length of identifiers now returns
  2048.  This is only for compatibility as Octave can store identifiers with
  up to 2^31 - 1 characters.

* Matlab has changed behavior for the function `diff` when the `order` of
  differences exceeds the number of elements for the working dimension.
  Octave now follows the new behavior which is to return an empty matrix.

* The functions `isequal` and `isequaln` now compare `single` values with
  `double` values exactly.  Previously, the `double` values were first
  rounded to single, so that `isequal (single (0.1), 0.1)` was true; it is now
  false (bug #69177, bug #69178).  The operator `==` still rounds.

* The function `isequaln` now compares the real and imaginary parts of complex
  values separately, as in Matlab.  Previously, all complex values with a NaN
  in either part were equal to each other, so that
  `isequaln (complex (NaN, 1), complex (1, NaN))` was true; it is now false
  (bug #68121).

* The functions `isequal` and `isequaln` no longer ignore trailing spaces when
  they compare cell arrays of strings.  Previously, the strings of each array
  were padded to the same length, so that
  `isequal ({"a", "bcd"}, {"a  ", "bcd"})` was true; it is now false
  (bug #68121).

* The functions `isequal` and `isequaln` no longer compare the `Dependent`
  properties of `classdef` objects, as in Matlab, nor their `Constant`
  properties.  The get methods of `Dependent` properties are no longer called
  (bug #68121).

* Access to the members of `classdef` classes is now enforced as in Matlab.
  The `Access`, `GetAccess`, and `SetAccess` attributes accept `"public"`,
  `"protected"`, `"private"`, or a list of classes such as `{?ClassA, ?ClassB}`.
  Private methods of a superclass are no longer inherited, and `fieldnames` no
  longer lists private properties.  Access values are case-sensitive for both
  properties and methods.

* The display of a `classdef` object now returns the value that `size` returns,
  which may be that of the class's own `size` method if it is defined, as in
  Matlab.  An object of size 1x1 is shown as `myclass with properties:`, any
  other size as `2x3 myclass array with properties:`.  A class without public
  properties is shown as `myclass with no properties.`.  The short form,
  `[2x3 myclass]`, that is used for a property value and in the Workspace
  window, return the same size.

* `classdef` properties now support `SetAccess = immutable`.  These properties
  can be initialized by a default expression or assigned a value in the defining
  class constructor when the object is created.  Later assignments and property
  setter methods are rejected.

* The member lists of `classdef` meta classes are now arrays of meta objects
  instead of cell arrays: for `mc = ?myclass`, `class (mc.MethodList)` returns
  `"meta.method"`, and `mc.SuperclassList` and `mc.InferiorClasses` hold
  `meta.class` objects.  Code that reads these lists with `cellfun` or with
  `{}` indexing **must change**; `{mc.MethodList.Name}` gives the method names.
  The historical names `SuperClasses` and `SuperClassList` remain available
  as hidden aliases of `SuperclassList`.

* Classes with unimplemented abstract methods or properties are abstract and
  cannot be instantiated.  Unknown class, property, and method attributes are
  now an error, as in Matlab.  The `Description` and `DetailedDescription`
  attributes affect metadata without replacing class help text.

* `methods` no longer prints the methods that a class inherits from `handle`,
  as in Matlab, but does note that some such methods exist; the list output
  argument from `methods` still includes them.

* `handle` objects can now be compared with `==`, `~=`, `<`, `<=`, `>`, and
  `>=`, as in Matlab.  Two handles are equal when they are the same object, and
  handles are ordered by the order in which they were created.  A class that
  declares no constructor now lists its implicit constructor in `MethodList`
  and `methods`.  `MethodList` includes declared constructors while `methods`
  omits any private or hidden constructor.

* `classdef` classes can now be enumerations, with their members listed in an
  `enumeration` block as `Red`, `Red ()`, or `Red (args)`.  Any arguments
  present are passed as inputs to the class constructor.  A member equals
  itself (an object) and its own name (text string) with `==`, `isequal`,
  `ismember`, `switch`, and the `strcmp` functions.  The functions `sort`,
  `unique`, `sortrows`, and the set functions order members in the order
  in which the class defines them.  The new functions `enumeration` and
  `isenum` list and test members, and `mc.EnumerationMemberList` holds
  `meta.EnumeratedValue` objects.  An enumeration class may derive from a
  numeric class or from `logical`, as in `classdef Level < int32`: its members
  have values from the inherited class, and those values are used with
  operators and built-in functions, and sort and compare by value.

* The functions `printf`, `fprintf`, and `sprintf`, and `error` and `warning`
  with a format, now accept objects, as in Matlab.  A `%s` conversion prints
  each element as the `char` method of its class returns it, so a member of an
  enumeration class prints as its name.  Other conversions use the values of
  the members of an enumeration class derived from a built-in class, and reject
  any other object.

* A `classdef` object used as a condition in `if`, `while`, or `until`, or as
  an operand of `&&` or `||`, is now converted by the `logical` method of its
  class, as in Matlab.  Previously, the method was not called and the object
  always counted as false.  An object whose class has no `logical` method and
  does not derive from a built-in class is now an error.

* A `classdef` subclass can no longer declare a property that a superclass
  already declares, except to implement an abstract property, or when the
  superclass property is private (its `GetAccess` private and its `SetAccess`
  private or immutable).  An object then keeps a value for each, and the
  methods of each class reach their own, as in Matlab.  A private property
  cannot implement an abstract one.  In an object of a subclass, `struct` and
  `save` name each private property of a superclass after its defining class,
  such as `Base.prop`, as Matlab's MAT-files do; neither `isprop` nor the
  `PropertyList` of the class reports it.  A file that names it by its plain
  name, as earlier versions of Octave wrote it, still loads.  `struct` returns
  every value, where Matlab returns one of those of the same name.

* A `classdef` class whose superclasses define different properties of the same
  name is now rejected when the class is defined, not when the property is first
  used.  A property that two superclasses inherit from a common superclass is no
  longer a conflict (bug #68227), and a concrete property that is not private
  implements an abstract one of the same name from another superclass.  The
  conflict is also allowed when all, or all but one, of the properties are
  private: an object keeps each private one beside the others, as in Matlab,
  and a private property does not implement an abstract one.

* The values of the `Access`, `GetAccess`, and `SetAccess` attributes of
  `classdef` members are now read as text and a name in them is no longer
  evaluated as a function.  Valid inputs are access levels, a quoted access
  level, `?ClassName`, and a cell array of `?ClassName` queries.
  Other attributes still accept expressions.

* A `classdef` method that overrides an inherited one now takes precedence over
  it, even when another superclass brings the inherited method as well.
  Previously this was a conflict in Octave, but now the behavior is
  Matlab-compatible.  A property may now share its name with an inherited
  method, or a method with an inherited property: dot syntax reaches the
  property and function-call syntax reaches the method.  A property private to a
  superclass does not hide a subclass method of the same name.  A property and
  a method of the same name in one class remain an error.

* A negated `classdef` attribute, written `~Name` or `!Name`, is now false,
  as in Matlab.  Previously, it was read as true and code such as
  `methods (~Static)` would declare static methods.  A negated access attribute
  is an error.

* Default values of `classdef` properties are now evaluated once the class is
  defined so that they may refer to the class itself, as in Matlab.  Default
  values may refer to a class's constant properties and to its static methods,
  with access to its private members (bugs #52582 and #65214).  A constant
  property whose default value depends on itself is an error.

* A handle object held by a constant `classdef` property can now be changed,
  as in Matlab, for example with `obj.Data.Value = 3` (bug #67512).  The
  constant property itself still cannot be assigned.

* A comma-separated list can now be assigned to a property of every element of
  a `classdef` object array, or of the indexed ones, as in Matlab.  For example,
  `[m.A] = c{:}` or `[m(2:3).A] = deal (7, 8)` (bug #68108).

* A method called with dot syntax on a `classdef` object array, as in `a.m` or
  `a.m (x)`, is now called once with the whole array, as in Matlab, the same as
  `m (a)` (bug #47755).  Previously, `a.m` called the method once for each
  element and `a.m (x)` was an error.

* A method that overloads a unary, binary, or colon operator is now called with
  `nargout` equal to the number of outputs requested from the expression, as in
  Matlab and as when the method is called by name.  For example,
  `[u, v] = x \ y` calls the method `mldivide` with `nargout` equal to 2.
  Previously, `nargout` was always 1.  An operator used as a statement, such as
  `x \ y;`, calls the method with `nargout` equal to 0, so `ans` is not set if
  the method then returns nothing (bug #69134).

* Every `classdef` class now has a hidden static method `empty`, as in Matlab,
  which creates an empty array of the class without calling its constructor:
  `myclass.empty` is 0x0 and `myclass.empty (0, 3)` is 0x3.  At least one
  dimension must be zero.  A method `empty` defined by the class, or by a
  superclass, takes precedence.

* Assigning a value into an array of another class, such as `A(4) = obj`, now
  converts it as Matlab does, with the method named after the class of the array
  or, for `classdef` arrays, its constructor.  Only a literal `[]` or `''`
  deletes elements of a `classdef` array (bug #61676).

* `save` now saves `onCleanup` objects in MAT-files (`-v6` and `-v7`) as
  Matlab does, and `load` reads the `onCleanup` objects of MAT-files written
  by Matlab.  As in Matlab, the cleanup task is not saved, and `save` warns
  that it is not preserved.  Previously, an `onCleanup` object aborted a save
  to a MAT-file.

* The option `"Timeout"` of `urlread`, `urlwrite`, and `weboptions` (and so of
  `webread` and `websave`) now limits, as in Matlab, the wait for the server
  to accept the connection or, during a transfer, to send more data.  A
  transfer that keeps receiving data is no longer cut off after `"Timeout"`
  seconds, which made `pkg install` fail with "Timeout was reached" for any
  package that took longer than 5 seconds to download.  In `urlread` and
  `urlwrite`, a `"Timeout"` of `Inf` now sets the longest timeout,
  2147.483647 seconds, as in `weboptions`.

* `sort` and `issorted` accept their modes in any case, the option
  `"MissingPlacement"` to put `NaN` first or last, and the option
  `"ComparisonMethod"` to compare values by magnitude (`"abs"`) or by real
  part (`"real"`), as `max` and `min` do; `issorted` also accepts
  `"strictascend"`, `"strictdescend"` and `"strictmonotonic"`.

* `issorted` accepts matrices and N-D arrays, which it checks along the first
  non-singleton dimension , or along `dim` in `issorted (A, dim)`.  The
  function previously only accepted vectors.

* `sortrows` accepts a sorting direction, `"ascend"` or `"descend"` in any
  case or a cell array with one for each column, which overrides the sign of a
  column number; the option `"MissingPlacement"` to put rows with `NaN` first
  or last; and the option `"ComparisonMethod"`.

### Alphabetical list of new functions added in Octave 12

* `diagnostics_show_caret`
* `enumeration`
* `fillmissing`
* `isenum`
* `ismissing`
* `issortedrows`
* `makima`
* `pagemtimes`
* `parse_kwargs`
* `rmmissing`
* `standardizeMissing`

### Deprecated functions, properties, and operators

The following functions and properties have been deprecated in Octave 12
and will be removed from Octave 14 (or whatever version is the second major
release after 12):

- Functions

        Function               | Replacement
        -----------------------|--------------------------


- Core

        Function                            | Replacement
        ------------------------------------|-------------------------------------------
        string_vector::list_in_columns (os) | string_vector::list_in_columns (os, width)
                                            |   width = command_editor::terminal_cols ()

The following features were deprecated in Octave 10 and have been removed from
Octave 12.

- Functions

        Function    | Replacement
        ------------|------------
        dsearch     | dsearchn

- Core

        Function                                     | Replacement
        ---------------------------------------------|-----------------------------------
        symbol_record_rep::mark_as_variable          | symbol_record_rep::mark_variable
        symbol_record_rep::unmark_as_variable        | symbol_record_rep::unmark_variable
        symbol_record::mark_as_variable              | symbol_record::mark_variable
        symbol_record::unmark_as_variable            | symbol_record::unmark_variable
        interpreter::verbose                         | interpreter::init_trace
        cmdline_options::verbose                     | cmdline_options::init_trace
        interpreter::read_init_files                 | interpreter::read_user_files
        cmdline_options::read_init_files             | cmdline_options::read_user_files
        __lo_ieee_isnan,    __lo_ieee_float_isnan    | std::isnan     or  isnan
        __lo_ieee_isfinite, __lo_ieee_float_isfinite | std::isfinite  or  isfinite
        __lo_ieee_isinf,    __lo_ieee_float_isinf    | std::isinf     or  isinf
        __lo_ieee_signbit,  __lo_ieee_float_signbit  | std::signbit   or  signbit

The following features were deprecated in Octave 11 and have been removed from
Octave 12.

- Function typedefs

    * `b_d_Mapper`
    * `b_c_Mapper`
    * `d_d_Mapper`
    * `d_c_Mapper`
    * `c_c_Mapper`
    * `b_f_Mapper`
    * `b_fc_Mapper`
    * `f_f_Mapper`
    * `f_fc_Mapper`
    * `fc_fc_Mapper`


### Functions removed without the usual deprecation period

The following changes have been made without the usual deprecation period of two
release cycles because the behavior of the function is neither
Matlab-compatible, nor mathematically as good as the replacement available in
the statistics package.

The following m-file functions have been removed from Octave 12:

        Function                | Replacement
        ------------------------|--------------------------------------------
        corr                    | statistics package corr

The following changes have been made without the usual deprecation period of two
release cycles because we believe that they are unlikely to have been used in
code outside of core Octave.

The header `oct-atomic.h` has been removed.  Use the `std::atomic` object
defined in the standard C++ header `<atomic>` instead.

The following C++ functions have been removed from Octave 12:

        Function                | Replacement
        ------------------------|--------------------------------------------
        octave_get_float_format | octave::mach_info::native_float_format
        octave_is_big_endian    | octave::mach_info::words_big_endian
                                | (or octave::mach_info::words_little_endian)
        octave_atomic_increment | ++std::atomic<...>
        octave_atomic_decrement | --std::atomic<...>

The exported `octave::cdef_manager` factory functions `make_class`,
`make_meta_class`, `make_property`, `make_attribute`, `make_method`, and
`make_package` have also been removed.  Use the `cdef_class`, `cdef_property`,
`cdef_method`, and `cdef_package` constructors with their corresponding
`*_opt_properties` structures.  For built-in metadata classes, call
`mark_as_meta_class` after construction; attribute properties use the
`cdef_property` constructor with the appropriate access and getter options.

### Function APIs changed without the usual deprecation period

The `Sparse` class for sparse matrices behaves similarly to the `Array` class
for full matrices.  The `Array` class provides a `data()` method which returns a
read-only `const` pointer to the underlying data, and a `rwdata()` method which
returns a pointer that can be used to modify the underlying data.  The `Sparse`
class did not follow these conventions, but has been modified in Octave 12 to
behave identically to the `Array` class.

        Old Function                | New Functions
        ----------------------------|--------------------------------------
        Sparse::data (write-access) | Sparse::rwdata
                                    | Sparse::rwridx (write-access to ridx)
                                    | Sparse::rwcidx (write-access to cidx)

The virtual functions `octave_base_value::all` and `octave_base_value::any`
have been changed to throw an error if the subclass type does not override `all`
and `any`.  The `all` and `any` function only work on numeric or logical input.
They will error if passed any other input.  In previous versions of Octave,
`all` and `any` returned 0 if the input type was neither numeric nor logical,
which is not MATLAB compatible.

The built-in functions `isequal` and `isequaln` use two new virtual methods
of `octave_base_value`.  Rebuild oct-files that define subclasses of
`octave_base_value` so their virtual tables include these methods.

### Command-line options removed without the usual deprecation period

The command-line option `-?` as a synonym for `-h` or `--help` has been removed
from

* mkoctfile
* octave-config

### Build system

- Octave now requires a C++ compiler that is compliant with C++20 (preferably
  with GNU extensions).

- Octave now requires GNU Make 4.3 or higher.

- The Qt GUI and Qt graphics toolkit now require GNU Readline.  If Readline
  is unavailable the build will abort unless --disable-readline configuration
  option is specified.  In this case, an Octave CLI will be built but without
  command-line editing or history.

- The configure option `--enable-link-all-dependencies` is no longer required
  and has been removed.

### Old release news

- [Octave 11.x](etc/NEWS.11.md)
- [Octave 10.x](etc/NEWS.10.md)
- [Octave 9.x](etc/NEWS.9.md)
- [Octave 8.x](etc/NEWS.8.md)
- [Octave 7.x](etc/NEWS.7.md)
- [Octave 6.x](etc/NEWS.6.md)
- [Octave 5.x](etc/NEWS.5.md)
- [Octave 4.x](etc/NEWS.4)
- [Octave 3.x](etc/NEWS.3)
- [Octave 2.x](etc/NEWS.2)
- [Octave 1.x](etc/NEWS.1)
