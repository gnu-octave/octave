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

## -*- texinfo -*-
## @deftypefn  {} {@var{B} =} fillmissing (@var{A}, "constant", @var{v})
## @deftypefnx {} {@var{B} =} fillmissing (@var{A}, @var{method})
## @deftypefnx {} {@var{B} =} fillmissing (@var{A}, @var{move_method}, @var{window_size})
## @deftypefnx {} {@var{B} =} fillmissing (@var{A}, @var{fill_function}, @var{window_size})
## @deftypefnx {} {@var{B} =} fillmissing (@dots{}, @var{dim})
## @deftypefnx {} {@var{B} =} fillmissing (@dots{}, @var{name}, @var{value})
## @deftypefnx {} {[@var{B}, @var{idx}] =} fillmissing (@dots{})
## Fill the missing values of @var{A}.
##
## The missing values of @var{A} are those that @code{ismissing} marks:
## @code{NaN} for floating point types and the empty character vector
## @qcode{''} for a cell array of character vectors.  Other classes, such as
## integers, logicals, and character arrays, have no missing values, so the
## output @var{B} is identical to @var{A} unless @qcode{"MissingLocations"}
## marks some locations.
##
## @var{A} can be a numeric, logical, or character array, or a cell array of
## character vectors.  @var{A} is filled along the first non-singleton
## dimension or along @var{dim} if specified.
##
## With @qcode{"constant"}, the missing values are replaced by @var{v}, a
## scalar or an array with one element for each vector along the operating
## dimension.  For example, if @code{size (@var{A})} is @code{[3, 5, 4]},
## filling along @var{dim} = 2 takes a @var{v} with 1 or 3*4 = 12 elements.
## The class of @var{v} must be suitable for @var{A}: numeric or logical for a
## numeric @var{A}, character for a character array, and a character vector or
## a cell array of them for a cell array of character vectors.
##
## @var{method} is one of:
##
## @table @asis
## @item  @qcode{"previous"}
## @itemx @qcode{"next"}
## @itemx @qcode{"nearest"}
## The previous, next, or nearest value that is not missing.  An element
## halfway between two values, as measured by @qcode{"SamplePoints"}, takes the
## next one.
##
## @item @qcode{"linear"}
## Linear interpolation of the neighboring values.
##
## @item @qcode{"spline"}
## Cubic spline interpolation.
##
## @item @qcode{"pchip"}
## Shape-preserving piecewise cubic Hermite interpolation.
##
## @item @qcode{"makima"}
## Modified Akima cubic Hermite interpolation.
## @end table
##
## The interpolation methods take numeric or logical @var{A} only.
##
## @var{move_method} is @qcode{"movmean"} or @qcode{"movmedian"}: the mean or
## median of a moving window of length @var{window_size}, measured in the
## units of @qcode{"SamplePoints"}.  A scalar @var{window_size} centers the
## window on the missing element, including the points before it within half
## the window and the points after it within less than half the window.  A
## two-element @var{window_size} @code{[@var{nb}, @var{na}]} includes the
## @var{nb} points before and @var{na} points after the element with both limits
## included.  These methods take numeric or logical @var{A} only.
##
## @var{fill_function} is a function handle called once for each gap with three
## arguments:
##
## @table @var
## @item A_values
## The elements of @var{A} in the window on either side of the gap, which may
## include missing values of other gaps.
##
## @item A_locs
## The locations of @var{A_values}, in the units of @qcode{"SamplePoints"}.
##
## @item gap_locs
## The locations of the elements of the gap.
## @end table
##
## It must return as many values as @var{gap_locs} has elements.
## @var{window_size} works as for @var{move_method}, except that the window
## extends on either side of the whole gap with both limits included.  When a
## one-sided window, @code{[@var{nb}, 0]} or @code{[0, @var{na}]}, meets a gap
## at that end of the data, the function is called with empty @var{A_values}
## and @var{A_locs}, so it may use only @var{gap_locs}.  Along a dimension in
## which @var{A} has length 1 a missing value has no neighbors, and it is
## returned unchanged.
##
## The following @var{name}, @var{value} pairs are accepted:
##
## @table @asis
## @item @qcode{"SamplePoints"}
## A sorted vector of distinct values with one element per element of @var{A}
## along the operating dimension giving the location of each.  The default is
## @code{1:size (@var{A}, @var{dim})}.  The interpolation and moving window
## methods measure distance with this option.
##
## @item @qcode{"EndValues"}
## How to fill the missing values before the first, and after the last, value
## that is not missing:
##
## @itemize
## @item @qcode{"extrap"} (default): with @var{method}.
##
## @item @qcode{"none"}: values are left missing.
##
## @item @qcode{"previous"}, @qcode{"next"}, @qcode{"nearest"},
## @qcode{"linear"}, @qcode{"spline"}, @qcode{"pchip"}, or @qcode{"makima"}:
## with the specified method.
##
## @item A scalar or an array with the size requirements of @var{v}: with that
## value.
## @end itemize
##
## @item @qcode{"MissingLocations"}
## A logical array of the size of @var{A} that marks its missing values, in
## place of those that @code{ismissing} finds.  It cannot be combined with
## @qcode{"MaxGap"}.
##
## @item @qcode{"MaxGap"}
## A positive scalar: the largest gap to fill, measured in the units of
## @qcode{"SamplePoints"} as the distance between the values on either side of
## the gap.  Larger gaps are left missing.  It cannot be combined with
## @qcode{"MissingLocations"}.
## @end table
##
## The optional output @var{idx} is a logical array of the size of @var{A},
## true where an element was filled.  An element filled with a missing value
## does not count.
##
## Matlab Compatibility: Octave chooses for consistency to deviate from Matlab
## behavior in these respects:
##
## @itemize
## @item
## @qcode{"EndValues"} also accepts the interpolation methods, which Matlab
## rejects.
##
## @item
## With a fill function, a vector along the operating dimension that is missing
## entirely is treated as end values, so the function is not called for it.
##
## @item
## With a fill function, a missing value along a dimension of length 1 is left
## unchanged, while Matlab fills it from a window that contains nothing.
## @end itemize
##
## @seealso{ismissing, rmmissing, standardizeMissing, interp1}
## @end deftypefn

function [B, idx] = fillmissing (A, varargin)

  if (nargin < 2 || nargin > 12)
    print_usage ();
  endif

  method = varargin{1};

  if (ischar (method))
    method = lower (method);
  elseif (! is_function_handle (method))
    error ("fillmissing: METHOD must be a character vector or a function handle");
  endif

  if (! (isnumeric (A) || islogical (A) || ischar (A) || iscellstr (A)))
    error ("fillmissing: A must be numeric, logical, character, or a cell array of character vectors");
  endif

  sz_A = size (A);
  ndims_A = numel (sz_A);

  dim = [];
  missing_locs = [];
  endgap_method = [];
  endgap_locs = [];
  endgap_val = [];
  fill_vals = [];
  idx_flag = (nargout > 1);
  maxgap = [];
  missinglocations = false;
  reshape_flag = false;
  samplepoints = [];
  standard_samplepoints = true;
  v = [];

  if (idx_flag)
    idx = false (sz_A);
  endif

  ## Process input arguments.
  if (is_function_handle (method))

    ## Verify function handle and window.
    if (nargin < 3)
      error ("fillmissing: a fill function must be followed by a window size");
    endif
    w = varargin{2};
    if (! (isnumeric (w) && isreal (w) && (isscalar (w) || numel (w) == 2)
           && all (isfinite (w)) && all (w >= 0)))
      error ("fillmissing: the window size must be a positive scalar or two non-negative values");
    endif
    ## Octave cannot count the inputs of a built-in function.  Call it
    ## unchecked, so that it raises its own error if it cannot take three.
    try
      n_in = nargin (method);
    catch
      n_in = Inf;
    end_try_catch
    if (n_in < 3)
      error ("fillmissing: the fill function must accept at least three inputs");
    endif
    move_fcn = method;
    method = "movfcn";
    window_size = varargin{2};
    next_varg = 3;

  else
    switch (method)
      case {"previous", "next", "nearest"}
        next_varg = 2;

      case {"linear", "spline", "pchip", "makima"}
        next_varg = 2;
        if (! (isnumeric (A) || islogical (A)))
          error ("fillmissing: interpolation methods are only valid for numeric input");
        endif

      case "constant"
        if (nargin < 3)
          error ("fillmissing: the 'constant' method must be followed by a fill value");
        endif

        v = varargin{2};
        if (iscellstr (A) && ischar (v))
          if (! (isrow (v) || isempty (v)))
            error ("fillmissing: a text fill value for a cell array A must be a row vector");
          endif
          v = {v};
        elseif (! (isscalar (v) || isempty (v)))
          v = v(:);
        endif

        if (! ischar (v) && isempty (v))
          error ("fillmissing: a numeric fill value cannot be empty");
        endif

        ## Type check v against A.
        if (((isnumeric (A) || islogical (A))
             && ! (isnumeric (v) || islogical (v)))
            || (ischar (A) && ! ischar (v))
            || (iscellstr (A) && ! iscellstr (v)))
          error ("fillmissing: the fill value must be of the same class as A");
        endif

        ## v can't be size checked until after processing rest of inputs.
        next_varg = 3;

      case {"movmean", "movmedian"}
        if (! (isnumeric (A) || islogical (A)))
          error ("fillmissing: the 'movmean' and 'movmedian' methods are only valid for numeric input");
        endif

        if (nargin < 3)
          error ("fillmissing: a moving window method must be followed by a window size");
        endif
        w = varargin{2};
        if (! (isnumeric (w) && isreal (w) && (isscalar (w) || numel (w) == 2)
               && all (isfinite (w)) && all (w >= 0)))
          error ("fillmissing: the window size must be a positive scalar or two non-negative values");
        endif
        window_size = varargin{2};
        next_varg = 3;

      otherwise
        error ("fillmissing: unknown fill method '%s'", method);
    endswitch
  endif

  ## Process any more parameters.
  if (next_varg < nargin)

    ## Set dim.  If specified, it is the only numeric option allowed next.
    if (isnumeric (varargin{next_varg}))
      dim = varargin{next_varg};
      if (! (isscalar (dim) && isindex (dim)))
        error ("fillmissing: DIM must be a positive integer");
      endif
      next_varg++;
    else
      ## Default dim is first non-singleton dimension.
      (dim = find (sz_A != 1, 1)) || (dim = 1);
    endif
    sz_A_dim = size (A, dim);

    ## Process any remaining inputs, must be name-value pairs.

    if (mod (nargin - next_varg, 2))
      error ("fillmissing: optional arguments must be NAME, VALUE pairs");
    endif

    while (next_varg < nargin)

      propname = varargin{next_varg};
      propval = varargin{next_varg + 1};
      next_varg = next_varg + 2;

      if (! (ischar (propname) && isrow (propname)))
        error ("fillmissing: parameter NAME must be a character vector");
      else
        propname = lower (propname);
      endif

      ## Input validation for names and values.
      switch (propname)

        case "samplepoints"
          ## val must be a sorted, unique, real vector the same size
          ## as size (A,dim).
          if (! (isnumeric (propval) && isreal (propval) && isvector (propval)
                 && (numel (propval) == sz_A_dim) && issorted (propval)
                 && (numel (propval) == numel (unique (propval)))))
            error ("fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length %d", sz_A_dim);
          endif
          samplepoints = propval(:);
          standard_samplepoints = all (diff (samplepoints, 1, 1) == 1);

        case "endvalues"
          ## For numeric A, val must be numeric scalar, a numeric array with
          ## numel equal to the elements orthogonal to the dim or certain
          ## string methods.  For non-numeric A, "constant" method is not valid.
          if (ischar (propval))
            propval = lower (propval);
            switch (propval)
              case {"extrap", "previous", "next", "nearest", "none"}
                endgap_method = propval;

              case {"linear", "spline", "pchip", "makima"}
                if (! (isnumeric (A) || islogical (A)))
                  error ("fillmissing: 'EndValues' method '%s' is only valid for numeric input", propval);
                endif
                endgap_method = propval;

              otherwise
                error ("fillmissing: invalid 'EndValues' method '%s'", propval);
            endswitch

          elseif (isnumeric (propval))
            if (! (isnumeric (A) || islogical (A)))
              error ("fillmissing: a numeric 'EndValues' is only valid for numeric input");
            endif
            endgap_method = "constant";
            endgap_val = propval;

          else
            error ("fillmissing: 'EndValues' must be numeric or a method name");
          endif

        case "missinglocations"

          if (! isempty (maxgap))
            error ("fillmissing: 'MissingLocations' and 'MaxGap' cannot be used together");
          endif

          ## val must be logical array same size as A.
          if (! (islogical (propval) && size_equal (A, propval)))
            error ("fillmissing: 'MissingLocations' must be a logical array of the same size as A");
          endif

          missinglocations = true;
          missing_locs = propval;

        case "maxgap"
          ## val must be a positive real scalar.
          if (! (isnumeric (propval) && isreal (propval) && isscalar (propval)
                 && propval > 0))
            error ("fillmissing: 'MaxGap' must be a positive real scalar");
          endif

          if (! isempty (missing_locs))
            error ("fillmissing: 'MissingLocations' and 'MaxGap' cannot be used together");
          endif

          maxgap = propval;

        case {"replacevalues", "datavariables"}
          error ("fillmissing: the '%s' option is only for tables, which Octave does not have", propname);

      otherwise
        error ("fillmissing: unknown parameter '%s'", propname);
      endswitch

    endwhile

  else
    ## No inputs after method.

    ## Default dim is first non-singleton dimension.
    (dim = find (sz_A != 1, 1)) || (dim = 1);
    sz_A_dim = size (A, dim);
  endif

  ## Reduce calls to size and avoid overruns checking sz_A for high dims.
  if (dim > ndims_A)
    sz_A = [sz_A, ones(1, dim - ndims_A)];
    ndims_A = numel (sz_A);
  endif

  ## Set defaults for any unspecified parameters.
  if (isempty (samplepoints))
    samplepoints = [1 : sz_A_dim]';
  endif
  if (isempty (missing_locs))
    missing_locs = ismissing (A);
  endif

  ## endvalues treated separately from interior missing_locs.
  if (isempty (endgap_method) || strcmp (endgap_method, "extrap"))
    endgap_method = method;
    if (strcmp (endgap_method, "constant"))
      endgap_val = v;
    endif
  endif

  ## missingvalues option not compatible with some methods and inputs:
  if (missinglocations && (isinteger (A) || islogical (A)))
    if (any (strcmp (method, ...
             {"linear", "spline", "pchip", "makima", "movmean", "movmedian"})))
      error ("fillmissing: method '%s' cannot be used with 'MissingLocations' for input of class '%s'", method, class (A));

    elseif (any (strcmp (endgap_method, ...
                         {"linear", "spline", "pchip", "makima"})))
      error ("fillmissing: 'EndValues' method '%s' cannot be used with 'MissingLocations' for input of class '%s'", endgap_method, class (A));
    endif
  endif

  ## Verify size of v and endgap_val for 'constant' methods, resize for A.
  orthogonal_size = [sz_A(1:dim-1), 1, sz_A(dim+1:end)];  # orthog. to dim size.
  numel_orthogonal = prod (orthogonal_size);  # numel perpen. to dim.
  if (strcmp (method, "constant") && ! isscalar (v))
    if (numel_orthogonal == 1)
      error ("fillmissing: the fill value must be a scalar");
    elseif (numel (v) != numel_orthogonal)
      error ("fillmissing: the fill value must be a scalar or an array of %d elements", numel_orthogonal);
    else
      v = reshape (v, orthogonal_size);
    endif
  endif

  if (strcmp (endgap_method, "constant") && ! isscalar (endgap_val))
    if (numel_orthogonal == 1)
      error ("fillmissing: 'EndValues' must be a scalar");
    elseif (numel (endgap_val) != numel_orthogonal)
      error ("fillmissing: 'EndValues' must be a scalar or an array of %d elements", numel_orthogonal);
    else
      endgap_val = reshape (endgap_val, orthogonal_size);
    endif
  endif

  ## Simplify processing by temporarily permuting A so operation always on dim1.
  ## Revert permutation at the end.
  dim_idx_perm = [1 : ndims_A];
  dim_idx_flip(1 : max (dim, ndims_A)) = {":"};
  dim_idx_flip(1) = [sz_A_dim:-1:1];

  if (dim != 1)
    dim_idx_perm([1, dim]) = [dim, 1];
    A = permute (A, dim_idx_perm);
    sz_A([1, dim]) = sz_A([dim, 1]);
    missing_locs = permute (missing_locs, dim_idx_perm);
    reshape_flag = true;
    orthogonal_size = [1, sz_A(2:end)];
    if (idx_flag)
      idx = false (sz_A);
    endif
    if (! isempty (v) && ! isscalar (v))
      v = permute (v, dim_idx_perm);
    endif
    if (! isempty (endgap_val) && ! isscalar (endgap_val))
      endgap_val = permute (endgap_val, dim_idx_perm);
    endif
  endif

  ## Precalculate fill data for several methods.
  zero_padding = zeros (orthogonal_size);
  samplepoints_expand = samplepoints(:, ones (1, prod (sz_A(2:end))));

  ## Find endgap locations.
  if (sz_A_dim < 3)
    ## All missing are endgaps.
    endgap_locs = missing_locs;
  else
    ## Use cumsums starting from first and last part in dim to find missing
    ## values in and adjacent to end locations.
    endgap_locs = cumprod (missing_locs,1) ...
                  | (cumprod (missing_locs(dim_idx_flip{:}),1))(dim_idx_flip{:});
  endif
  ## Remove endgap_locs from missing_locs to avoid double processing.
  missing_locs(endgap_locs) = false;
  ## Every missing element, whether filled or not.  "MaxGap" below may leave
  ## gaps unfilled, and their elements are no data to interpolate from.
  all_missing_locs = missing_locs | endgap_locs;

  ## Remove elements from missing and end location arrays if maxgap specified.
  if (! isempty (maxgap))
    ## missing_locs: If samplepoints value diff on either side of missing
    ## elements is > maxgap, remove those values.
    ## For endgaps, use diff of inside and missing end samplepoint values
    ## and remove from endgaps.

    ## First check gapsize of any interior missings in missing_locs.
    if (any (missing_locs(:)))
      ## Locations in front of gaps
      loc_before = [diff(missing_locs,1,1); zero_padding] == 1;
      ## Locations in back of gaps
      loc_after = diff ([zero_padding; missing_locs],1,1) == -1;

      ## Value of samplepoints at front and back locs
      sampvals_before = samplepoints_expand(loc_before);
      sampvals_after = samplepoints_expand(loc_after);

      ## Evaluate which gaps are too big to fill.
      gaps_to_remove = (sampvals_after - sampvals_before) > maxgap;

      ## Convert those gaps into an array element list.
      idxs_to_remove = ...
        arrayfun ("colon", (find (loc_before))(gaps_to_remove) + 1, ...
                           (find (loc_after))(gaps_to_remove) - 1, ...
                           "UniformOutput", false);
      ## Remove those elements from missing_locs.
      missing_locs([idxs_to_remove{:}]) = false;

    endif

    ## Then do any endgaps.
    if (any (endgap_locs(:)))
      ## If any are all missing, remove for any value of maxgap.
      endgap_locs &= ! prod (endgap_locs, 1);

      if (sz_A_dim == 2 && (abs (samplepoints(2) - samplepoints(1)) > maxgap))
        ## Shortcut - all missings are ends and exceed maxgap.
        endgap_locs(:) = false;
      else

        ## Check gap size of front endgaps.

        ## Find loc element after gap.
        nextvals = sum (cumprod (endgap_locs,1)) + 1;

        ## Compare diff between values at those points and at base with maxgap.
        ## Indexing the column of samplepoints with the row of nextvals gives
        ## a column, so shape it as nextvals, one value for each column of A.
        ends_to_remove = abs (reshape (samplepoints(nextvals), size (nextvals))
                              - samplepoints(1)) > maxgap;

        ## Remove any with gap>maxgap.
        endgap_locs(cumprod (endgap_locs,1) & ends_to_remove) = false;

        ## Flip, repeat for back endgaps, then unflip and remove.
        nextvals =  sum (cumprod (endgap_locs(dim_idx_flip{:}),1)) + 1;
        ends_to_remove = abs (reshape (samplepoints(end:-1:1)(nextvals), size (nextvals))
                              - samplepoints(end)) > maxgap;
        endgap_locs(cumprod (endgap_locs(dim_idx_flip{:}), 1)(dim_idx_flip{:})
                    & ends_to_remove) = false;
      endif
    endif
  endif

  if (any (strcmp (endgap_method, {"movmean", "movmedian", "movfcn"})))
    ## These methods only called for endgaps with "extrap", so endgaps
    ## are processed together in the missing_locs section.
    missing_locs |= endgap_locs;
    endgap_locs(:) = false;
  endif

  ## Actually fill the missing data.

  ## Process central missing values (all gaps bound by two valid datapoints).
  ## For each method, calculate fill_vals, which will be used in assignment
  ## A(missing_locs) = fill_vals, and if idx_flag, populate idx.
  if (any (missing_locs(:)))
    switch (method)

      case "constant"
        if (isscalar (v))
          fill_vals = v;
        else
          fill_vals = (missing_locs .* v)(missing_locs);
        endif

        if (idx_flag)
          ## If any v are the missing type, those get removed from idx
          ## unless using 'missinglocations'.
          if (! missinglocations && any (miss_v = ismissing (v)))
            idx(missing_locs) = true;
            idx(missing_locs & miss_v) = false;
          else
            idx(missing_locs) = true;
          endif
        endif

      case {"previous", "next", "nearest", "linear"}
        ## Find element locations bounding each gap.
        loc_before = [diff(missing_locs, 1, 1); zero_padding] == 1;
        loc_after = diff ([zero_padding; missing_locs], 1, 1) == -1;
        gapsizes = find (loc_after) - find (loc_before) - 1;
        gap_count_idx = [1 : numel(gapsizes); gapsizes'];

        switch (method)
          case "previous"
            fill_vals = repelems (A(loc_before), gap_count_idx)';

          case "next"
            fill_vals = repelems (A(loc_after), gap_count_idx)';

          case {"nearest", "linear"}
            ## Determine which missings go with values before or after
            ## gap based on samplevalue distance. (Equal dist goes to after.)

            ## Find sample values before and after gaps.
            sampvals_before = samplepoints_expand(loc_before);
            sampvals_after = samplepoints_expand(loc_after);

            ## Build cell with linear indices of elements in each gap.
            gap_locations = arrayfun ("colon", find (loc_before) + 1, ...
                                               find (loc_after) - 1, ...
                                               "UniformOutput", false);

            ## Get sample values at those elements.
            [sampvals_in_gaps, ~] = ind2sub (sz_A, [gap_locations{:}]);
            sampvals_in_gaps = samplepoints(sampvals_in_gaps);

            ## Expand first and last vectors for each gap point.
            Avals_before = repelems (A(loc_before), gap_count_idx)';
            Avals_after = repelems (A(loc_after), gap_count_idx)';

            switch (method)
              case "nearest"
                ## Calculate gap mid point for each gap element.
                sampvals_midgap = ...
                  repelems ((sampvals_before + sampvals_after)/2, gap_count_idx)';

                ## Generate fill vectors sorting elements into nearest before
                ## or after.
                prev_fill = (sampvals_in_gaps < sampvals_midgap);
                next_fill = (sampvals_in_gaps >= sampvals_midgap);
                fill_vals = A(missing_locs);
                fill_vals(prev_fill) = Avals_before(prev_fill);
                fill_vals(next_fill) = Avals_after(next_fill);

              case "linear"
                ## Expand samplepoint values for interpolation x-values.
                sampvals_before = repelems (sampvals_before, gap_count_idx)';
                sampvals_after = repelems (sampvals_after, gap_count_idx)';

                ## Linearly interpolate:
                fill_vals = ((Avals_after - Avals_before) ...
                                   ./ (sampvals_after - sampvals_before)) ...
                                   .* (sampvals_in_gaps - sampvals_before) ...
                                   + Avals_before;
            endswitch
        endswitch

        if (idx_flag)
          ## Mid gaps will always be filled by above methods.
          idx(missing_locs) = true;
        endif

      case {"spline", "pchip", "makima"}
        ## Pass more complex interpolations to interp1.

        ## FIXME: vectorized 'linear' is ~10-100x faster than using interp1.
        ## Look to speed these up as well.

        ## Identify columns needing interpolation to reduce empty operations.
        cols_to_use = any (missing_locs, 1);

        ## missinglocations may send columns with NaN and less than 2
        ## real values resulting in interp1 error.  Trim those columns,
        ## pre-populate fill_vals with NaN, mark as filled.

        if (missinglocations)
          fill_vals = NaN (sum (missing_locs(:, cols_to_use)(:)), 1);

          cols_enough_points = ...
            (sum (! isnan (A) & (! missing_locs), 1) > 1) & cols_to_use;

          interp_cols = (cols_enough_points & cols_to_use);

          interp_vals = ...
            (missing_locs & cols_enough_points)(missing_locs & cols_to_use);

          fill_vals(interp_vals) = ...
            other_interpolants (A(:, interp_cols), ...
                                missing_locs(:, interp_cols), ...
                                all_missing_locs(:, interp_cols), ...
                                method, samplepoints);

        else
          fill_vals = ...
            other_interpolants (A(:, cols_to_use), ...
                                missing_locs(:, cols_to_use), ...
                                all_missing_locs(:, cols_to_use), ...
                                method, samplepoints);
        endif

        if (idx_flag)
          idx(missing_locs) = true;
        endif

      case {"movmean", "movmedian"}
        ## Check window size versus smallest sample gaps.  If window smaller,
        ## nothing to do, break out early.  With 'missinglocations', a marked
        ## value becomes NaN if there is nothing in its window.
        if (missinglocations
            || (isscalar (window_size)
                && (window_size/2 >= min (diff (samplepoints))))
            || (isvector (window_size)
                && (sum (window_size) >= min (diff (samplepoints)))))

          ## Matlab compatibility: A column marked entirely is left unchanged.
          missing_locs &= ! all (missing_locs, 1);

          switch (method)
            case "movmean"
              if (sz_A_dim > 1)
                ## A NaN that 'missinglocations' does not mark is no value to
                ## average either.
                allmissing = (missing_locs | endgap_locs | isnan (A))(:,:);

                ## Create temporary flattened array for processing,
                A_sum = A(:,:);
                A_sum(allmissing) = 0;

                if (standard_samplepoints
                    && all (round (window_size) == window_size))
                  ## Window size based on vector elements.

                  ## Faster codepath for uniform, unit-spacing samplepoints
                  ## and integer valued window sizes.

                  if (isscalar (window_size))
                    window_width = window_size;
                    if (mod (window_size, 2))
                      ## Odd window size:
                      ## Equal number of values on either side of gap.
                      window_size = (window_width - 1) .* [0.5, 0.5];
                    else
                      ## Even window size:
                      ## One extra element on previous side of gap.
                      window_size(1) = window_width/2;
                      window_size(2) = window_size(1) - 1;
                    endif
                  else
                    window_width = window_size(1) + window_size(2) + 1;
                  endif

                  ## Use columnwise convolution of windowing vector and A for
                  ## vectorized summation.
                  conv_vector = ones (window_width, 1);

                  A_sum = convn (A_sum, conv_vector, "full");
                  A_sum = A_sum(1 + window_size(2):end - window_size(1), :);

                  ## Get count of values contributing to convolution to account
                  ## for missing elements and to calculate mean.
                  A_sum_count = convn (! allmissing, conv_vector, "full");
                  A_sum_count = ...
                    A_sum_count(1 + window_size(2):end - window_size(1), :);

                else
                  ## Window size based on sample point distance.  Works for
                  ## non-integer, non-uniform values.

                  ## Use A_sum (flattened to 2D), project slice windows in dim3
                  ## automatic broadcasting to get window summations & counts

                  samplepoints_shift = ...
                    samplepoints(:, ones (1, sz_A_dim)) - samplepoints';

                  if (isscalar (window_size))
                    ## [nb, na)
                    window_size = window_size * [-0.5, 0.5];
                    samplepoints_slice_windows = ...
                      permute (samplepoints_shift >= window_size(1) ...
                               & samplepoints_shift < window_size(2), [1,3,2]);
                  else
                    ## [nb, na]
                    window_size(1) = -window_size(1);
                    samplepoints_slice_windows = ...
                      permute (samplepoints_shift >= window_size(1) ...
                               & samplepoints_shift <= window_size(2), [1,3,2]);
                  endif

                  ## An Inf outside of a window counts as 0, but Inf * 0 is NaN.
                  A_tmp = A_sum .* samplepoints_slice_windows;
                  A_tmp(! samplepoints_slice_windows & isinf (A_sum)) = 0;
                  A_sum = permute (sum (A_tmp, 1), [3,2,1]);

                  A_sum_count = ...
                    permute (sum (! allmissing & samplepoints_slice_windows, 1), [3,2,1]);
                endif

                ## Build fill values.
                fill_vals = NaN (nnz (missing_locs), 1);  # for empty windows
                fillable_gaps = missing_locs(:,:) & A_sum_count;
                fill_vals(fillable_gaps(missing_locs(:,:))) = ...
                  A_sum(fillable_gaps) ./ A_sum_count(fillable_gaps);
              endif

            case "movmedian"

              if (sz_A_dim > 1)

                if (missinglocations)
                  ## Median assumes empty locs have NaN.  Missinglocations
                  ## may point to a non-NaN number that will be assumed valid.
                  ## Replace with NaNs.
                  A(missing_locs) = NaN;
                endif

                cols_to_use = any (missing_locs(:,:), 1);

                samplepoints_shift = ...
                  samplepoints(:, ones (1, sz_A_dim)) - samplepoints';

                if (isscalar (window_size))
                  window_size = window_size * [-0.5, 0.5];

                  ## [nb, na)
                  samplepoints_slice_windows = ...
                    permute (samplepoints_shift >= window_size(1) ...
                             & samplepoints_shift < window_size(2), [1,3,2]);
                else
                  window_size(1) = -window_size(1);

                  ## [nb, na]
                  samplepoints_slice_windows = ...
                    permute (samplepoints_shift >= window_size(1) ...
                             & samplepoints_shift <= window_size(2), [1,3,2]);
                endif

                ## Use moving window slices to project A and use custom function
                ## for vectorized full array median computation.
                A_med = A(:, cols_to_use);
                nan_slice_windows = double (samplepoints_slice_windows);
                nan_slice_windows(! samplepoints_slice_windows) = NaN;
                A_med_slices = A_med .* nan_slice_windows;
                A_med = permute (columnwise_median (A_med_slices), [3 2 1]);

                fillable_gaps = missing_locs(:, cols_to_use);
                fill_vals = A_med(fillable_gaps);
              endif

          endswitch

          if (idx_flag)
            ## Matlab compatibility: NaNs filled back in by movmean and
            ## movmedian should *not* show as filled.
            idx(missing_locs) = ! isnan (fill_vals);
          endif

        endif

      case "movfcn"

        ## For each gap construct:
        ## xval - data values in window on either side of gap, including
        ## other missing values
        ## xloc - sample point values for those xval
        ## gap_loc - sample point values for gap elements
        ## If window has xval fully empty skip processing gap.

        ## missing_locs might include endgap_locs.
        ## Need to build gap locations accounting for both types.

        ## Missing values can include more than just numeric inputs.

        ## Windows containing no data points (e.g., endgaps when the window is
        ## one sided, [3 0] or [0 2]) are still passed to the mov_fcn, with
        ## empty value and location vectors, as MATLAB passes them: the fill
        ## function may depend only on the gap's own location.

        if (isscalar (window_size))
          window_size = window_size * [-0.5, 0.5];
        else
          window_size(1) = -window_size(1);
        endif

        ## Midgap bounds
        loc_before = [diff(missing_locs, 1, 1); zero_padding] == 1;
        loc_after = diff ([zero_padding; missing_locs], 1, 1) == -1;

        ## Front/back endgap locations and bounds
        front_gap_locs = logical (cumprod (missing_locs, 1));
        front_next_locs = diff ([zero_padding; front_gap_locs], 1, 1) == -1;

        back_gap_locs = ...
          logical (cumprod (missing_locs(dim_idx_flip{:}), 1)(dim_idx_flip{:}));

        back_prev_locs = [diff(back_gap_locs, 1, 1); zero_padding] == 1;

        ## Remove gap double counting.
        back_gap_locs &= ! front_gap_locs;
        loc_before &= ! back_prev_locs;
        loc_after &= ! front_next_locs;

        ## Build gap location array using gap starts and lengths.
        ## Simplest to use front / mid / back ordering, track later with sort.
        gap_start_locs = [find(front_gap_locs & [true; false(sz_A_dim-1,1)])(:);
                          find(circshift (loc_before, 1, 1))(:);
                          find(circshift (back_prev_locs, 1, 1))(:)];

        gapsizes = [(sum (front_gap_locs, 1))(any (front_gap_locs, 1))(:);
                    find(loc_after) - find(loc_before) - 1;
                    (sum (back_gap_locs, 1))(any (back_gap_locs, 1))(:)];

        ## Separate arrayfun/cellfun faster than single fun with
        ## composite anonymous function.
        gap_locations = arrayfun ("colon", gap_start_locs,
                                           gap_start_locs + gapsizes - 1,
                                           "UniformOutput", false);

        gap_locations = cellfun ("transpose", gap_locations, ...
                                 "UniformOutput", false);

        ## Sorting index to bridge front-mid-back and linear index ordering.
        [~, gap_full_sort_idx] = sort (vertcat (gap_locations{:}));

        ## Remove front or back gaps from gapsizes & gap_locations.
        ## If front/back window size = 0, or if full column is missing.

        ## Index to track empty/removed elements.
        removed_element_idx = true (numel (gap_full_sort_idx), 1);
        removed_front_elements = 0;
        removed_back_elements = 0;

        ## Simple front/back gap trimming for either window size = 0.

        if (any (missing_col_gaps = (gapsizes == sz_A_dim)))
          missing_col_elements = ...
            repelems (missing_col_gaps, [1:numel(gapsizes); gapsizes'])';
          removed_element_idx(missing_col_elements) = false;
          gap_locations(missing_col_gaps) = [];
          gapsizes(missing_col_gaps) = [];

        endif

        if (! isempty (gapsizes))
          gap_sample_values = ...
            cellfun_subsref (gap_locations, false, {samplepoints_expand});

          ## Build [row,column] locations array for windows around each gap.
          ## X holds the sample points of one gap.  Its window is the rows
          ## within reach before the first of them and after the last.
          window_rows = @(x) ...
            find ((samplepoints >= x(1) + window_size(1) & samplepoints < x(1))
                  | (samplepoints > x(end)
                     & samplepoints <= x(end) + window_size(2)));
          window_points_r_c = cell (numel (gapsizes), 2);
          window_points_r_c(:,1) = cellfun (window_rows, gap_sample_values, ...
                                            "UniformOutput", false);
          window_points_r_c(:,2) = cellfun ( ...
               @(x,y) (fix ((x(1)-1)/sz_A_dim)+1)(ones (size (y))), ...
                 gap_locations, window_points_r_c(:,1), "UniformOutput",false);

          if (! isempty (gapsizes))
            ## Aval = A values at window locations
            ## Aloc = sample values at window locations
            A_window_indexes = ...
              cellfun ("sub2ind", {sz_A}, ...
                       window_points_r_c(:,1), window_points_r_c(:,2), ...
                       "UniformOutput", false);
            Aval = cellfun_subsref (A_window_indexes, false, {A});
            Aloc = cellfun_subsref (window_points_r_c(:,1), false, {samplepoints});

            ## Build fill values.  A window can be empty, when a one-sided
            ## window meets a gap at that end of the data, and the fill function
            ## is still called with empty values and locations, as Matlab calls
            ## it.  A function that cannot take them is reported as such rather
            ## than leaking whatever it raised.
            try
              fill_vals_C = ...
                cellfun (move_fcn, Aval, Aloc, gap_sample_values(:,1), ...
                         "UniformOutput", false);
            catch err
              if (any (cellfun ("isempty", Aval)))
                error ("fillmissing: the fill function failed when called with empty value and location arguments");
              else
                rethrow (err);
              endif
            end_try_catch

            ## The fill function returns one value for the whole gap or one
            ## for each of its elements.
            n_fill = cellfun ("numel", fill_vals_C);
            if (! all (n_fill == gapsizes | n_fill == 1))
              error ("fillmissing: the fill function must return one value or as many values as the gap has elements");
            endif
            for k = find (n_fill == 1 & gapsizes != 1).'
              fill_vals_C{k} = repmat (fill_vals_C{k}, gapsizes(k), 1);
            endfor

            [~, gap_trim_sort_idx] = sort (vertcat (gap_locations{:}));
            ## A fill function may return its values as a row or a column.
            fill_vals_C = cellfun (@(c) c(:), fill_vals_C, ...
                                   "UniformOutput", false);
            fill_vals_trim = cell2mat (fill_vals_C);
            if (! isempty (fill_vals_trim))
              fill_vals = A(missing_locs);  # prefill to include missing vals
              fill_vals(removed_element_idx(gap_full_sort_idx)) = ...
                fill_vals_trim(gap_trim_sort_idx);

              if (idx_flag)
                ## For movfcn with A of type having missing:
                ## Any outputs still containing class's 'missing' values are
                ## counted as not filled in idx, even if the value was put there
                ## by the movfcn.  This is true even if missinglocations is
                ## used.  If missinglocations changed a value with no apparent
                ## change, it still shows up as filled.  If A has no missing
                ## value (int or logical), then without missinglocations, idx is
                ## always empty.  With missinglocations, compatible behavior is
                ## undefined as Matlab 2022a has an apparent bug producing a
                ## error message saying missinglocations with int/logical needs
                ## a method that includes function handle.  Expect behavior
                ## should match other methods, where any processed missing value
                ## should be marked as filled no matter the fill value.
                if ((isnumeric (A) && ! isinteger (A))
                    || ischar (A) || iscellstr (A))
                  idx(missing_locs) = ! ismissing (fill_vals);

                elseif (missinglocations)
                  ## Any missing_locs processed and not skipped must become true.
                  idx(missing_locs) = removed_element_idx(gap_full_sort_idx);
                endif
              endif
            endif
          endif
        endif
    endswitch

    if (! isempty (fill_vals))
      A(missing_locs) = fill_vals;
      fill_vals = [];
    endif

  endif

  ## Process endgaps:
  if (any (endgap_locs(:)))
    switch (endgap_method)
      case "none"
        endgap_locs(:) = false;

      case "constant"
        if (isscalar (endgap_val))
          fill_vals = endgap_val;
        else
          fill_vals = (endgap_locs .* endgap_val)(endgap_locs);
        endif
        if (idx_flag)
          ## If any v are the missing type, those get removed from idx
          ## unless using 'missinglocations'.
          idx(endgap_locs) = true;
          if (! missinglocations) && any (miss_ev = ismissing (endgap_val))
            idx(endgap_locs & miss_ev) = false;
          endif
        endif

      case {"previous", "next", "nearest", "linear", "spline", "pchip", "makima"}
        ## All of these methods require sz_A_dim >= 2.  shortcut path otherwise.
        if (sz_A_dim < 2)
          endgap_locs(:) = false;
        else

          switch (endgap_method)
            case "previous"
              ## Remove any gaps at front of array, includes all-missing cols.
              endgap_locs(logical (cumprod (endgap_locs,1))) = false;

              if (any (endgap_locs(:)))

                ## Find locations of the 'prev' value to use for filling.
                subsval_loc = [diff(endgap_locs, 1, 1); zero_padding] == 1;

                ## Calculate the number of spots each 'prev' needs to fill.
                gapsizes = (sum (endgap_locs, 1))(any (endgap_locs, 1))(:);

                ## Construct substitution value vector.
                fill_vals = ...
                  repelems (A(subsval_loc), [1:numel(gapsizes); gapsizes'])';
              endif

            case "next"
              ## Remove any gaps at back of array from endgap_locs
              ## including any all-missing columns.
              tmp = cumprod (endgap_locs(dim_idx_flip{:}), 1)(dim_idx_flip{:});
              endgap_locs(logical (tmp)) = false;
              clear ('tmp');

              if (any (endgap_locs(:)))
                ## Find locations of the 'next' value to use for filling.
                subsval_loc = diff ([zero_padding; endgap_locs],1,1) == -1;
                ## Calculate the number of spots each 'next' needs to fill.
                gapsizes = (sum (endgap_locs, 1))(any (endgap_locs, 1))(:);
                ## Construct substitution value vector.
                fill_vals = repelems (A(subsval_loc), ...
                                      [1:numel(gapsizes); gapsizes'])';
              endif

            case "nearest"

              ## Remove any all-missing columns.
              endgap_locs &= (! prod (endgap_locs, 1));

              if (any (endgap_locs(:)))
                ## Find front end info.
                front_gap_locs = logical (cumprod (endgap_locs, 1));
                front_next_loc = ...
                  diff ([zero_padding; front_gap_locs], 1, 1) == -1;
                front_gapsizes = ...
                  (sum (front_gap_locs, 1))(any (front_gap_locs,1))(:);

                ## Find back end info.
                back_gap_locs = ...
                  logical (cumprod (endgap_locs(dim_idx_flip{:}), 1)(dim_idx_flip{:}));
                back_prev_loc = [diff(back_gap_locs, 1, 1); zero_padding] == 1;
                back_gapsizes = ...
                  (sum (back_gap_locs, 1))(any (back_gap_locs,1))(:);

                ## Combine into fill variables.
                [~, fb_sort_idx] = ...
                  sort ([find(front_gap_locs); find(back_gap_locs)]);
                fillval_loc = [find(front_next_loc); find(back_prev_loc)];
                gapsizes = [front_gapsizes; back_gapsizes];

                ## Construct substitution value vector with sort order to mix
                ## fronts and backs in column order.
                fill_vals = (repelems (A(fillval_loc), ...
                             [1:numel(gapsizes); gapsizes'])')(fb_sort_idx);
              endif


            case "linear"
              ## Endgaps not guaranteed to have enough points to interpolate.
              cols_to_use = ...
                (sum (! all_missing_locs, 1) > 1) & any (endgap_locs, 1);
              interp_locs = ! all_missing_locs & cols_to_use;
              endgap_locs &= cols_to_use;

              if (any (endgap_locs(:)))

                ## Number of data points in each column up to each row.
                ## Its first row equal to K is the row of data point K.
                n_points = cumsum (interp_locs, 1);
                n_total = n_points(end,:);
                n_points = n_points(:,:);

                ## Process front endgaps:
                front_gap_locs = logical (cumprod (endgap_locs, 1));
                fill_vals_front = [];

                if (any (front_gap_locs(:)))
                  ## Linear indices of the first two data points in the column
                  ## of each gap element.
                  [~, row_1] = max (n_points == 1, [], 1);
                  [~, row_2] = max (n_points == 2, [], 1);
                  [~, col] = find (front_gap_locs(:,:));
                  front_interppoint_1 = (col - 1) * sz_A_dim + row_1(col)(:);
                  front_interppoint_2 = (col - 1) * sz_A_dim + row_2(col)(:);
                  front_interp_Avals = ...
                    A([front_interppoint_1, front_interppoint_2]);
                  front_interp_sampvals = ...
                    samplepoints_expand([front_interppoint_1, front_interppoint_2]);
                  front_gap_loc_sampvals = samplepoints_expand(front_gap_locs);

                  ## Hack for vector automatic orientation forcing col vector.
                  if (isvector (front_interp_Avals))
                    front_interp_Avals = front_interp_Avals(:).';
                  endif
                  if (isvector (front_interp_sampvals))
                    front_interp_sampvals = front_interp_sampvals(:).';
                  endif

                  ## Perform interpolation for every gap point.
                  interp_slopes_front = diff (front_interp_Avals, 1, 2) ...
                                        ./ diff (front_interp_sampvals, 1, 2);
                  fill_vals_front = interp_slopes_front ...
                                    .* (front_gap_loc_sampvals ...
                                        - front_interp_sampvals(:,1)) ...
                                    + front_interp_Avals(:,1);
                endif

                ## Process back endgaps.
                back_gap_locs = ...
                  cumprod (endgap_locs(dim_idx_flip{:}), 1)(dim_idx_flip{:});
                back_gap_locs = logical (back_gap_locs);
                fill_vals_back = [];

                if (any (back_gap_locs(:)))
                  ## Linear indices of the last two data points in the column
                  ## of each gap element.
                  [~, row_1] = max (n_points == n_total - 1, [], 1);
                  [~, row_2] = max (n_points == n_total, [], 1);
                  [~, col] = find (back_gap_locs(:,:));
                  back_interppoint_1 = (col - 1) * sz_A_dim + row_1(col)(:);
                  back_interppoint_2 = (col - 1) * sz_A_dim + row_2(col)(:);

                  ## Build linear interpolant vectors.
                  back_interp_Avals = ...
                    A([back_interppoint_1, back_interppoint_2]);
                  back_interp_sampvals = ...
                    samplepoints_expand([back_interppoint_1, back_interppoint_2]);
                  back_gap_loc_sampvals = samplepoints_expand(back_gap_locs);

                  ## Hack for vector automatic orientation forcing col vector.
                  if (isvector (back_interp_Avals))
                    back_interp_Avals = back_interp_Avals(:).';
                  endif
                  if (isvector (back_interp_sampvals))
                    back_interp_sampvals = back_interp_sampvals(:).';
                  endif

                  ## Perform interpolation for every gap point.
                  interp_slopes_back = diff (back_interp_Avals, 1, 2) ...
                                       ./ diff (back_interp_sampvals, 1, 2);
                  fill_vals_back = ...
                    interp_slopes_back .* (back_gap_loc_sampvals ...
                                           - back_interp_sampvals(:,1)) ...
                    + back_interp_Avals(:,1);
                endif

                [~, fb_sort_idx] = ...
                  sort ([find(front_gap_locs); find(back_gap_locs)]);
                fill_vals = [fill_vals_front; fill_vals_back](fb_sort_idx);
              endif

            case {"spline", "pchip", "makima"}
              ## endgap_locs not guaranteed to have 2 points.
              ## Need to ignore columns with < 2 values, or with nothing to do.
              cols_to_use = (sum (! all_missing_locs, 1) > 1) ...
                             & any (endgap_locs, 1);
              ## Trim out unused cols from endgap_locs.
              endgap_locs &= cols_to_use;

              if (missinglocations)
                ## missinglocations may send columns with NaN and less than 2
                ## real values resulting in interp1 error.  Trim those columns,
                ## prepopulate fill_vals with NaN, mark as filled.

                fill_vals = NaN (sum (endgap_locs(:, cols_to_use)(:)), 1);

                cols_enough_points = ...
                  (sum (! isnan (A) & (! endgap_locs), 1) > 1) & cols_to_use;

                interp_cols = (cols_enough_points & cols_to_use);

                interp_vals = (endgap_locs ...
                               & cols_enough_points)(endgap_locs & cols_to_use);

                fill_vals(interp_vals) = ...
                  other_interpolants (A(:, interp_cols), ...
                                      endgap_locs(:, interp_cols), ...
                                      all_missing_locs(:, interp_cols), ...
                                      endgap_method, samplepoints);

              else
                fill_vals = ...
                  other_interpolants (A(:, cols_to_use), ...
                                      endgap_locs(:, cols_to_use), ...
                                      all_missing_locs(:, cols_to_use), ...
                                      endgap_method, samplepoints);
              endif
          endswitch
        endif

        if (idx_flag)
          idx(endgap_locs) = true;
        endif

    endswitch

    ## Some methods remove fill locations, only process if not empty.
    if (any (endgap_locs(:)))
      ## Replace missings with appropriate fill values.
      A(endgap_locs) = fill_vals;
    endif
  endif

  if (reshape_flag)
    ## Revert permutation.
    B = permute (A, dim_idx_perm);
    if (idx_flag)
      idx = permute (idx, dim_idx_perm);
    endif
  else
    B = A;
  endif

endfunction


## Utility fcn for cellfun (@(x) A(x), x, "UniformOutput", true/false).
## ~50% faster than anonymous function call.
## pass A, x, and truefalse.
## If nargout > 1, repeat for C2 with B(x), C3 with C(x), etc.
function varargout = cellfun_subsref (x, TF, varargin)

  x_C = num2cell (struct ("type", "()", "subs", num2cell (x)));
  for (idx = 1 : numel (varargin))
    varargout{idx} = ...
      cellfun ("subsref", varargin{idx}, x_C, "UniformOutput", TF);
  endfor

endfunction


function fill_vals = other_interpolants (data_array,
                                         primary_locs, secondary_locs,
                                         method, samplepoints)
  ## Use interp1 to perform more complex interpolations.  
  ## Will only be performed on numerical data.
  ## primary_locs is missing_locs or endgap_locs, whichever the fill_vals are
  ## being returned for.  secondary_locs marks every missing element, filled
  ## or not; none of them is data for the fit.
  ##
  ## FIXME: splitting out from columnwise cellfun to interp1 would increase
  ## speed a lot, but cannot count on same number of elements being processed
  ## in each column.
  ##
  ## Will error on any columns without at least two non-NaN interpolation
  ## values.

  ## A NaN that 'MissingLocations' does not mark is data, and as in Matlab it
  ## makes NaN every fill that its interpolant reaches.  interp1 already does
  ## this for "pchip", but ignores NaN for "spline" and "makima".  Leave the
  ## NaN out of their fit and set the fills it reaches to NaN afterwards.
  data_locs = ! (primary_locs | secondary_locs);
  nan_cols = [];
  fit_locs = data_locs;
  if (any (strcmp (method, {"spline", "makima"})))
    nan_locs = data_locs & isnan (data_array);
    nan_cols = find (any (nan_locs, 1));
    fit_locs &= ! nan_locs;
  endif

  ## Find logical data and empty location indices for each column to be
  ## used in columnwise call to interp1 (cast as columnwise cell arrays).

  interp_data_locs = num2cell (fit_locs, 1);
  interp_locs_tofill = num2cell (primary_locs, 1);

  ## Build cell arrays with sample and interp values to pass to interp1.
  [A_interpvalues, interp_samplevals] = ...
    cellfun_subsref (interp_data_locs, false, num2cell (data_array, 1), {samplepoints});

  interp_empty_samplevals = ...
    cellfun_subsref (interp_locs_tofill, false, {samplepoints});

  ## Generate fill_vals using interp1 for missing locations.
  fill_vals = ...
    vertcat (cellfun ("interp1", interp_samplevals, A_interpvalues,
                      interp_empty_samplevals, {method}, {"extrap"},
                      "UniformOutput", false){:});

  if (! isempty (nan_cols))
    reached = false (size (primary_locs));
    if (strcmp (method, "spline"))
      ## A spline is fitted to the whole column, so a NaN reaches every fill.
      reached(:, nan_cols) = primary_locs(:, nan_cols);
    else
      ## A makima piece between data points k and k+1 depends on data points
      ## k-2 to k+3.  The pieces at the ends serve extrapolation.
      for col = nan_cols
        n = sum (data_locs(:, col));
        k = cumsum (data_locs(:, col))(primary_locs(:, col));
        k = min (max (k, 1), n - 1);
        nan_idx = find (isnan (data_array(data_locs(:, col), col))).';
        reached(primary_locs(:, col), col) = ...
          any (nan_idx >= k - 2 & nan_idx <= k + 3, 2);
      endfor
    endif
    fill_vals(reached(primary_locs)) = NaN;
  endif
endfunction


function med = columnwise_median (x)
  ## Take a column of values, ignore any NaN values, return the median of
  ## what's left.  Return NaN if no values.  Uses only built-in fns to avoid 3x
  ## 'median' slowdown.

  szx = size (x);

  if (isempty (x))
    med = NaN ([1, szx(2:end)]);

  elseif (isvector (x))
    x = x(! isnan (x));
    x = sort (x);
    n = numel (x);
    if (mod (n, 2))
      ## odd
      med = x((n+1)/2);
    elseif (n > 0)
      ## even
      med = (x(n/2) + x((n/2)+1))/2;
    else
      ## Only called for types with missing = NaN.
      med = NaN;
    endif

  else
    x = sort (x, 1);  # NaNs sent to bottom.
    n = sum (! isnan (x), 1);
    m_idx_odd = logical (mod (n, 2));  # 0 even or zero, 1 odd.
    m_idx_even = !m_idx_odd & (n != 0);
    k = floor ((n + 1) ./ 2);

    med = NaN ([1, szx(2:end)]);

    if (! ismatrix (x))
      szx = [szx(1), prod(szx(2:end))];
    endif

    if (any (m_idx_odd(:)))
      x_idx_odd = sub2ind (szx, k(m_idx_odd)(:), find (m_idx_odd)(:));
      med(m_idx_odd) = x(x_idx_odd);
    endif

    if (any (m_idx_even(:)))
      k_even = k(m_idx_even)(:);
      x_idx_even = sub2ind (szx, [k_even, k_even+1], ...
                                 (find (m_idx_even))(:, [1, 1]));
      med(m_idx_even) = sum (x(x_idx_even), 2) / 2;
    endif
  endif

endfunction


%!assert (fillmissing ([1, 2, 3], "constant", 99), [1, 2, 3])
%!assert (fillmissing ([1, 2, NaN], "constant", 99), [1, 2, 99])
%!assert (fillmissing ([NaN, 2, NaN], "constant", 99), [99, 2, 99])
%!assert (fillmissing ([1, 2, 3]', "constant", 99), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN]', "constant", 99), [1, 2, 99]')

%!assert (fillmissing ([1, 2, 3; 4, 5, 6], "constant", 99), [1, 2, 3; 4, 5, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "constant", 99), ...
%!        [1, 2, 99; 4, 99, 6])
%!assert (fillmissing ([NaN, 2, NaN; 4, NaN, 6], "constant", [97, 98, 99]), ...
%!        [97, 2, 99; 4, 98, 6])

%!test
%! x = cat (3, [1, 2, NaN; 4, NaN, 6], [NaN, 2, 3; 4, 5, NaN]);
%! y = cat (3, [1, 2, 99; 4, 99, 6], [99, 2, 3; 4, 5, 99]);
%! assert (fillmissing (x, "constant", 99), y);
%! y = cat (3, [1, 2, 96; 4, 95, 6], [97, 2, 3; 4, 5, 99]);
%! assert (fillmissing (x, "constant", [94:99]), y);
%! assert (fillmissing (x, "constant", [94:99]'), y);
%! assert (fillmissing (x, "constant", permute ([94:99], [1 3 2])), y);
%! assert (fillmissing (x, "constant", [94, 96, 98; 95, 97, 99]), y);
%! assert (fillmissing (x, "constant", [94:99], 1), y);
%! y = cat (3, [1, 2, 96; 4, 97, 6], [98, 2, 3; 4, 5, 99]);
%! assert (fillmissing (x, "constant", [96:99], 2), y);
%! y = cat (3, [1, 2, 98; 4, 97, 6], [94, 2, 3; 4, 5, 99]);
%! assert (fillmissing (x, "constant", [94:99], 3), y);
%! y = cat (3, [1, 2, 92; 4, 91, 6], [94, 2, 3; 4, 5, 99]);
%! assert (fillmissing (x, "constant", [88:99], 99), y);

%!test
%! x = reshape ([1:24], 4, 3, 2);
%! x([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! y = x;
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [94, 95, 95, 96, 96, 97, 97, 98, 99, 99];
%! assert (fillmissing (x, "constant", [94:99], 1), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [92, 93, 94, 92, 95, 97, 99, 98, 97, 98];
%! assert (fillmissing (x, "constant", [92:99], 2), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [88, 93, 94, 96, 99, 89, 91, 94, 97, 98];
%! assert (fillmissing (x, "constant", [88:99], 3), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [76, 81, 82, 84, 87, 89, 91, 94, 97, 98];
%! assert (fillmissing (x, "constant", [76:99], 99), y);

## Tests with different endvalues behavior
%!assert (fillmissing ([1, 2, 3], "constant", 99, "endvalues", 88), [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 99, "endvalues", 88), ...
%!        [1, 99, 3])
%!assert (fillmissing ([1, 2, NaN], "constant", 99, "endvalues", 88), ...
%!        [1, 2, 88])
%!assert (fillmissing ([NaN, 2, 3], "constant", 99, "endvalues", 88), ...
%!        [88, 2, 3])
%!assert (fillmissing ([NaN, NaN, 3], "constant", 99, "endvalues", 88), ...
%!        [88, 88, 3])
%!assert (fillmissing ([1, NaN, NaN], "constant", 99, "endvalues", 88), ...
%!        [1, 88, 88])
%!assert (fillmissing ([NaN, 2, NaN], "constant", 99, "endvalues", 88), ...
%!        [88, 2, 88])
%!assert (fillmissing ([NaN, 2, NaN]', "constant", 99, "endvalues", 88), ...
%!        [88, 2, 88]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "constant", 99, "endvalues", 88),
%!        [1, 99, 3, 99, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "constant", 99, "endvalues", 88),
%!        [1, 99, 99, 99, 5])
%!assert (fillmissing ([NaN, NaN, NaN, NaN, 5], "constant", 99, "endvalues", 88),
%!        [88, 88, 88, 88, 5])
%!assert (fillmissing ([1, NaN, 3, 4, NaN], "constant", 99, "endvalues", 88),
%!        [1, 99, 3, 4, 88])
%!assert (fillmissing ([1, NaN, 3, 4, NaN], "constant", 99, 1, "endvalues", 88),
%!        [1, 88, 3, 4, 88])
%!assert (fillmissing ([1, NaN, 3, 4, NaN], "constant", 99, 1, "endvalues", "extrap"),
%!        [1, 99, 3, 4, 99])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! y = x;
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y([1, 2, 5, 6, 10, 13, 16, 18, 19, 20, 21, 22]) = 88;
%! y([8]) = 99;
%! assert (fillmissing (x, "constant", 99, "endvalues", 88), y);
%! assert (fillmissing (x, "constant", 99, 1, "endvalues", 88), y);
%! y = x;
%! y([1, 2, 5, 8, 10, 13, 16, 19, 22]) = 88;
%! y([6, 18, 20, 21]) = 99;
%! assert (fillmissing (x, "constant", 99, 2, "endvalues", 88), y);
%! y(y == 99) = 88;
%! assert (fillmissing (x, "constant", 99, 3, "endvalues", 88), y);
%! assert (fillmissing (x, "constant", 99, 4, "endvalues", 88), y);
%! assert (fillmissing (x, "constant", 99, 99, "endvalues", 88), y);
%! y([8]) = 94;
%! assert (fillmissing (x, "constant", [92:99], 1, "endvalues", 88), y);
%! y([6, 8, 18, 20, 21]) = [96, 88, 99, 98, 99];
%! assert (fillmissing (x, "constant", [94:99], 2, "endvalues", 88), y);
%! y = x;
%! y(isnan (y)) = 88;
%! assert (fillmissing (x, "constant", [88:99], 3, "endvalues", 88), y);
%! y = x;
%! y(isnan (y)) = [82, 82, 83, 83, 94, 85, 86, 87, 87, 88, 88, 88, 89];
%! assert (fillmissing (x, "constant", [92:99], 1, "endvalues", [82:89]), y);
%! y = x;
%! y(isnan (y)) = [84, 85, 85, 96, 85, 84, 87, 87, 99, 87, 98, 99, 87];
%! assert (fillmissing (x, "constant", [94:99], 2, "endvalues", [84:89]), y);
%! y = x;
%! y(isnan (y)) = [68, 69, 72, 73, 75, 77, 68, 71, 73, 74, 75, 76, 77];
%! assert (fillmissing (x, "constant", [88:99], 3, "endvalues", [68:79]), y);
%! assert (fillmissing (x, "constant", [88:93; 94:99]', 3, "endvalues", ...
%!                      [68:73; 74:79]'), y)

%!test
%! x = reshape ([1:24],4,3,2);
%! x([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! y = x;
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [94, 95, 95, 96, 96, 97, 97, 98, 99, 99];
%! assert (fillmissing (x, "constant", [94:99], 1), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [92, 93, 94, 92, 95, 97, 99, 98, 97, 98];
%! assert (fillmissing (x, "constant", [92:99], 2), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [88, 93, 94, 96, 99, 89, 91, 94, 97, 98];
%! assert (fillmissing (x, "constant", [88:99], 3), y);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [76, 81, 82, 84, 87, 89, 91, 94, 97, 98];
%! assert (fillmissing (x, "constant", [76:99], 99), y);

## Test next and previous.
%!assert (fillmissing ([1, 2, 3], "previous"), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "next"), [1, 2, 3])
%!assert (fillmissing ([1; 2; 3], "previous"), [1; 2; 3])
%!assert (fillmissing ([1; 2; 3], "next"), [1; 2; 3])
%!assert (fillmissing ([1, 2, NaN], "previous"), [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "next"), [1, 2, NaN])
%!assert (fillmissing ([NaN, 2, NaN], "previous"), [NaN, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "next"), [2, 2, NaN])
%!assert (fillmissing ([1, NaN, 3], "previous"), [1, 1, 3])
%!assert (fillmissing ([1, NaN, 3], "next"), [1, 3, 3])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "previous", 1), ...
%!        [1, 2, NaN; 4, 2, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "previous", 2), ...
%!        [1, 2, 2; 4, 4, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "previous", 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "next", 1), [1, 2, 6; 4, NaN, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "next", 2), [1, 2, NaN; 4, 6, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "next", 3), ...
%!        [1, 2, NaN; 4, NaN, 6])

%!test
%! x = reshape ([1:24], 4, 3, 2);
%! x([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! y = x;
%! y([1, 6, 7, 9, 14, 19, 22, 23]) = [2, 8, 8, 10, 15, 20, 24, 24];
%! assert (fillmissing (x, "next", 1), y);
%! y = x;
%! y([1, 6, 7, 14, 16]) = [5, 10, 11, 18, 20];
%! assert (fillmissing (x, "next", 2), y);
%! y = x;
%! y([1, 6, 9, 12]) = [13, 18, 21, 24];
%! assert (fillmissing (x, "next", 3), y);
%! assert (fillmissing (x, "next", 99), x);
%! y = x;
%! y([6, 7, 12, 14, 16, 19, 22, 23]) = [5, 5, 11, 13, 15, 18, 21, 21];
%! assert (fillmissing (x, "previous", 1), y);
%! y = x;
%! y([6, 7, 9, 12, 19, 22, 23]) = [2, 3, 5, 8, 15, 18, 15];
%! assert (fillmissing (x, "previous", 2), y);
%! y = x;
%! y([14, 16, 22, 23]) = [2, 4, 10, 11];
%! assert (fillmissing (x, "previous", 3), y);
%! assert (fillmissing (x, "previous", 99), x);

## Test next and previous with other 'EndValues'.
%!assert (fillmissing ([1, 2, 3], "constant", 0, "endvalues", "previous"), ...
%!        [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "constant", 0, "endvalues", "next"), ...
%!        [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "endvalues", "previous"), ...
%!        [1, 0, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "endvalues", "next"), ...
%!        [1, 0, 3])
%!assert (fillmissing ([1, 2, NaN], "constant", 0, "endvalues", "previous"), ...
%!        [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "constant", 0, "endvalues", "next"), ...
%!        [1, 2, NaN])
%!assert (fillmissing ([1, NaN, NaN], "constant", 0, "endvalues", "previous"),
%!        [1, 1, 1])
%!assert (fillmissing ([1, NaN, NaN], "constant", 0, "endvalues", "next"), ...
%!        [1, NaN, NaN])
%!assert (fillmissing ([NaN, 2, 3], "constant", 0, "endvalues", "previous"), ...
%!        [NaN, 2, 3])
%!assert (fillmissing ([NaN, 2, 3], "constant", 0, "endvalues", "next"), ...
%!        [2, 2, 3])
%!assert (fillmissing ([NaN, NaN, 3], "constant", 0, "endvalues", "previous"),
%!        [NaN, NaN, 3])
%!assert (fillmissing ([NaN, NaN, 3], "constant", 0, "endvalues", "next"), ...
%!        [3, 3, 3])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "endvalues", "previous"),
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "endvalues", "next"), ...
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, ...
%!                     "endvalues", "previous"), [NaN, 2, 0, 4, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, ...
%!                     "endvalues", "next"), [2, 2, 0, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 1, ...
%!                     "endvalues", "previous"), [NaN, 2, NaN, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 1, ...
%!                     "endvalues", "next"), [NaN, 2, NaN, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 2, ...
%!                     "endvalues", "previous"), [NaN, 2, 0, 4, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 2, ...
%!                     "endvalues", "next"), [2, 2, 0, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 3, ...
%!                     "endvalues", "previous"), [NaN, 2, NaN, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 3, ...
%!                     "endvalues", "next"), [NaN, 2, NaN, 4, NaN])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([5, 6, 8, 18]) = [4, 4, 0, 17];
%! assert (fillmissing (x, "constant", 0, "endvalues", "previous"), y);
%! assert (fillmissing (x, "constant", 0, 1, "endvalues", "previous"), y);
%! y = x;
%! y([6, 10, 18, 20, 21]) = [0, 7, 0, 0, 0];
%! assert (fillmissing (x, "constant", 0, 2, "endvalues", "previous"), y);
%! y = x;
%! y([16, 19, 21]) = [4, 7, 9];
%! assert (fillmissing (x, "constant", 0, 3, "endvalues", "previous"), y);
%! assert (fillmissing (x, "constant", 0, 4, "endvalues", "previous"), x);
%! assert (fillmissing (x, "constant", 0, 99, "endvalues", "previous"), x);
%! y = x;
%! y([1, 2, 8, 10, 13, 16, 22]) = [3, 3, 0, 11, 14, 17, 23];
%! assert (fillmissing (x, "constant", 0, "endvalues", "next"), y);
%! assert (fillmissing (x, "constant", 0, 1, "endvalues", "next"), y);
%! y = x;
%! y([1, 2, 5, 6, 8, 18, 20, 21]) = [4, 11, 11, 0, 11, 0, 0, 0];
%! assert (fillmissing (x, "constant", 0, 2, "endvalues", "next"), y);
%! y = x;
%! y([2, 5]) = [14, 17];
%! assert (fillmissing (x, "constant", 0, 3, "endvalues", "next"), y);
%! assert (fillmissing (x, "constant", 0, 4, "endvalues", "next"), x);
%! assert (fillmissing (x, "constant", 0, 99, "endvalues", "next"), x);

## Tests for nearest
%!assert (fillmissing ([1, 2, 3], "nearest"), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3]', "nearest"), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN], "nearest"), [1, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "nearest"), [2, 2, 2])
%!assert (fillmissing ([1, NaN, 3], "nearest"), [1, 3, 3])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "nearest", 1), ...
%!        [1, 2, 6; 4, 2, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "nearest", 2), ...
%!        [1, 2, 2; 4, 6, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "nearest", 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "nearest"), [1, 3, 3, 5, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "nearest", ...
%!                     "samplepoints", [0, 1, 2, 3, 4]), ...
%!        [1, 3, 3, 5, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "nearest",
%!                     "samplepoints", [0.5, 1, 2, 3, 5]),
%!        [1, 1, 3, 3, 5])

%!test
%! x = reshape ([1:24], 4, 3, 2);
%! x([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! y = x;
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [2, 5, 8, 10, 11, 15, 15, 20, 21, 24];
%! assert (fillmissing (x, "nearest", 1), y);
%! y = x;
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = ...
%!   [5, 10, 11, 5, 8, 18, 20, 15, 18, 15];
%! assert (fillmissing (x, "nearest", 2), y);
%! y = x;
%! y([1, 6, 9, 12, 14, 16, 22, 23]) = [13, 18, 21, 24, 2, 4, 10, 11];
%! assert (fillmissing (x, "nearest", 3), y);
%! assert (fillmissing (x, "nearest", 99), x);

## Tests for nearest with diff endvalue behavior
%!assert (fillmissing ([1, 2, 3], "constant", 0, "endvalues", "nearest"), ...
%!        [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "endvalues", "nearest"), ...
%!        [1 0 3])
%!assert (fillmissing ([1, 2, NaN], "constant", 0, "endvalues", "nearest"), ...
%!        [1, 2, 2])
%!assert (fillmissing ([1, NaN, NaN], "constant", 0, "endvalues", "nearest"),
%!        [1, 1, 1])
%!assert (fillmissing ([NaN, 2, 3], "constant", 0, "endvalues", "nearest"), ...
%!        [2, 2, 3])
%!assert (fillmissing ([NaN, NaN, 3], "constant", 0, "endvalues", "nearest"),
%!        [3, 3, 3])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "endvalues", "nearest"),
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, "endvalues", "nearest"), ...
%!        [2, 2, 0, 4, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 1, "endvalues", "nearest"), ...
%!        [NaN, 2, NaN, 4, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 2, "endvalues", "nearest"), ...
%!        [2, 2, 0, 4, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 0, 3, "endvalues", "nearest"), ...
%!        [NaN, 2, NaN, 4, NaN])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([1, 2, 5, 6, 8, 10, 13, 16, 18, 22]) = [3, 3, 4, 4, 0, 11, 14, 17, 17, 23];
%! assert (fillmissing (x, "constant", 0, "endvalues", "nearest"), y);
%! assert (fillmissing (x, "constant", 0, 1, "endvalues", "nearest"), y);
%! y = x;
%! y([1, 2, 5, 6, 8, 10, 18, 20, 21]) = [4, 11, 11, 0, 11, 7, 0, 0, 0];
%! assert (fillmissing (x, "constant", 0, 2, "endvalues", "nearest"), y);
%! y = x;
%! y([2, 5, 16, 19, 21]) = [14, 17, 4, 7, 9];
%! assert (fillmissing (x, "constant", 0, 3, "endvalues", "nearest"), y);
%! assert (fillmissing (x, "constant", 0, 99, "endvalues", "nearest"), x);

## Tests for linear
%!assert (fillmissing ([1, 2, 3], "linear"), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3]', "linear"), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN], "linear"), [1, 2, 3])
%!assert (fillmissing ([NaN, 2, NaN], "linear"), [NaN, 2, NaN])
%!assert (fillmissing ([1, NaN, 3], "linear"), [1, 2, 3])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "linear", 1), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "linear", 2), [1, 2, 3; 4, 5, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "linear", 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "linear"), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "linear", ...
%!                     "samplepoints", [0, 1, 2, 3, 4]), ...
%!        [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "linear", ...
%!                     "samplepoints", [0, 1.5, 2, 5, 14]), ...
%!        [1, 2.5, 3, 3.5, 5], eps)

%!test
%! x = reshape ([1:24], 4, 3, 2);
%! x([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! assert (fillmissing (x, "linear", 1), reshape ([1:24], 4, 3, 2));
%! y = reshape ([1:24], 4, 3, 2);
%! y([1, 9, 14, 19, 22, 23]) = NaN;
%! assert (fillmissing (x, "linear", 2), y);
%! y = reshape ([1:24], 4, 3, 2);
%! y([1, 6, 7, 9, 12, 14, 16, 19, 22, 23]) = NaN;
%! assert (fillmissing (x, "linear", 3), y);
%! assert (fillmissing (x, "linear", 99), x);

## Tests for linear with diff endvalue behavior
%!assert (fillmissing ([1, 2, 3], "linear", "endvalues", 0), [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "linear", "endvalues", 0), [1, 2, 3])
%!assert (fillmissing ([1, 2, NaN], "linear", "endvalues", 0), [1, 2, 0])
%!assert (fillmissing ([1, NaN, NaN], "linear", "endvalues", 0), [1, 0, 0])
%!assert (fillmissing ([NaN, 2, 3], "linear", "endvalues", 0), [0, 2, 3])
%!assert (fillmissing ([NaN, NaN, 3], "linear", "endvalues", 0), [0, 0, 3])
%!assert (fillmissing ([NaN, NaN, NaN], "linear", "endvalues", 0), [0, 0, 0])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "linear", "endvalues", 0), ...
%!        [0, 2, 3, 4, 0])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "linear", 1, "endvalues", 0), ...
%!        [0, 2, 0, 4, 0])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "linear", 2, "endvalues", 0), ...
%!        [0, 2, 3, 4, 0])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "linear", 3, "endvalues", 0), ...
%!        [0, 2, 0, 4, 0])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([1, 2, 5, 6, 10, 13, 16, 18, 19, 20, 21, 22]) = 0;
%! y(8) = 8;
%! assert (fillmissing (x, "linear", "endvalues", 0), y);
%! assert (fillmissing (x, "linear", 1, "endvalues", 0), y);
%! y = x;
%! y([1, 2, 5, 8, 10, 13, 16, 19, 22]) = 0;
%! y([6, 18, 20, 21]) = [6, 18, 20, 21];
%! assert (fillmissing (x, "linear", 2, "endvalues", 0), y);
%! y = x;
%! y(isnan (y)) = 0;
%! assert (fillmissing (x, "linear", 3, "endvalues", 0), y);
%! assert (fillmissing (x, "linear", 99, "endvalues", 0), y);

## Tests with linear only on endvalues
%!assert (fillmissing ([1, 2, 3], "constant", 99, "endvalues", "linear"), ...
%!        [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 99, "endvalues", "linear"), ...
%!        [1, 99, 3])
%!assert (fillmissing ([1, NaN, 3, NaN], "constant", 99, "endvalues", "linear"),
%!        [1, 99, 3, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, "endvalues", "linear"), ...
%!        [1, 2, 99, 4, 5])
%!assert (fillmissing ([NaN, 2, NaN, NaN], "constant", 99, "endvalues", "linear"), ...
%!        [NaN, 2, NaN, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, ...
%!                     "endvalues", "linear", "samplepoints", [1, 2, 3, 4, 5]),
%!        [1, 2, 99, 4, 5])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, ...
%!                     "endvalues", "linear", "samplepoints", [0, 2, 3, 4, 10]),
%!        [0, 2, 99, 4, 10])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, "endvalues", "Linear"), ...
%!        [1, 2, 99, 4, 5])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, "endvalues", "NEAREST"), ...
%!        [2, 2, 99, 4, 4])

## Test other interpolants
%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([1, 6, 10, 18, 20, 21]) = [2.5, 5, 8.5, 17.25, 21, 21.75];
%! assert (fillmissing (x, "linear", 2, "samplepoints", [2 4 8 10]), y, eps);
%! y([1, 6, 10, 18, 20, 21]) = [2.5, 4.5, 8.5, 17.25, 21.5, 21.75];
%! assert (fillmissing (x, "spline", 2, "samplepoints", [2, 4, 8, 10]), y, eps);
%! y([1, 6, 10, 18, 20, 21]) = ...
%!   [2.5, 4.559386973180077, 8.5, 17.25, 21.440613026819925, 21.75];
%! assert (fillmissing (x, "pchip", 2, "samplepoints", [2, 4, 8, 10]), ...
%!         y, 10*eps);

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([1, 6, 10, 18, 20, 21]) = ...
%!   [2.5, 4.609523809523809, 8.5, 17.25, 21.390476190476186, 21.75];
%! assert (fillmissing (x, "makima", 2, "samplepoints", [2, 4, 8, 10]), ...
%!         y, 1e-14);

## End values of several columns, values from Matlab R2024a
%!assert (fillmissing ([NaN, NaN; NaN, 2; 3, 4; 5, 6; 7, 8], "linear"), ...
%!        [-1, 0; 1, 2; 3, 4; 5, 6; 7, 8])
%!assert (fillmissing ([NaN, NaN, NaN; 1, NaN, 1; 2, 2, 2; 3, 3, 3], "linear"),
%!        [0, 0, 0; 1, 1, 1; 2, 2, 2; 3, 3, 3])
%!assert (fillmissing ([1, 2; NaN, NaN; 3, 4; NaN, 6; NaN, NaN], "linear"), ...
%!        [1, 2; 2, 3; 3, 4; 4, 6; 5, 8])
%!assert (fillmissing ([NaN, NaN; NaN, 2; 3, 4; 5, 6; 7, NaN], "nearest"), ...
%!        [3, 2; 3, 2; 3, 4; 5, 6; 7, 6])
%!assert (fillmissing ([NaN, NaN; 1, 2; 3, 4], "nearest"), [1, 2; 1, 2; 3, 4])
%!assert (fillmissing ([NaN, 1, 4, NaN, 16, 25, NaN], "makima"), ...
%!        [3.7000000000000011, 1, 4, 9.2071428571428555, 16, 25, 34.80952380952381], 1e-12)

## Fill functions, values from Matlab R2026b
%!assert (fillmissing (reshape ([1, NaN, 3, 4, NaN, 6, 7, 8], 2, 2, 2), ...
%!                     @(x,y,z) 0, 3), cat (3, [1, 3; 0, 4], [0, 7; 6, 8]))
%!assert (fillmissing ("a b", @(x,y,z) "x", 3, "MissingLocations", ...
%!                     logical ([0, 1, 0])), "axb")

## A fill function may return one value for the whole gap
%!assert (fillmissing ([1, NaN, NaN, 4], @(x,y,z) 7, 3), [1, 7, 7, 4])
%!assert (fillmissing ([1, NaN, NaN, 4, NaN, 6], @(x,y,z) 7, 3), ...
%!        [1, 7, 7, 4, 7, 6])

## Classes without missing values
%!assert (fillmissing (int8 ([1, 2, 3]), "linear"), int8 ([1, 2, 3]))
%!assert (fillmissing (true (1, 3), "spline"), true (1, 3))
%!assert (fillmissing ({"a", ""}, "constant", {"x"}), {"a", "x"})

## Test other interpolants code path on endvalues
%!assert (fillmissing ([1, 2, 3], "constant", 99, "endvalues", "spline"), ...
%!        [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 99, "endvalues", "spline"), ...
%!        [1, 99, 3])
%!assert (fillmissing ([1, NaN, 3, NaN], "constant", 99, "endvalues", "spline"),
%!        [1, 99, 3, 4])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, "endvalues", "spline"), ...
%!        [1, 2, 99, 4, 5])
%!assert (fillmissing ([NaN, 2, NaN, NaN], "constant", 99, "endvalues", "spline"), ...
%!        [NaN, 2, NaN, NaN])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, ...
%!                     "endvalues", "spline", "samplepoints", [1, 2, 3, 4, 5]),
%!        [1, 2, 99, 4, 5])
%!assert (fillmissing ([NaN, 2, NaN, 4, NaN], "constant", 99, ...
%!                     "endvalues", "spline", "samplepoints", [0, 2, 3, 4, 10]),
%!        [0, 2, 99, 4, 10])

## Test movmean
%!assert (fillmissing ([1, 2, 3], "movmean", 1), [1, 2, 3])
%!assert (fillmissing ([1, 2, NaN], "movmean", 1), [1, 2, NaN])
%!assert (fillmissing ([1, 2, 3], "movmean", 2), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "movmean", [1, 0]), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3]', "movmean", 2), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN], "movmean", 2), [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "movmean", [1, 0]), [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "movmean", [1, 0]'), [1, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmean", 2), [NaN, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmean", [1, 0]), [NaN, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmean", [0, 1]), [2, 2, NaN])
%!assert (fillmissing ([NaN, 2, NaN], "movmean", [0, 1.1]), [2, 2, NaN])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmean", [3, 0]), [1, 1, 3, 2, 5])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmean", 3, 1), ...
%!        [1, 2, 6; 4, 2, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmean", 3, 2), ...
%!        [1, 2, 2; 4, 5, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmean", 3, 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmean", 99), [1, 3, 3, 3, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmean", 99, 1), ...
%!        [1, NaN, 3, NaN, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', "movmean", 99, 1), ...
%!        [1, 3, 3, 3, 5]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmean", 99, 2), [1, 3, 3, 3, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', "movmean", 99, 2), ...
%!        [1, NaN, 3, NaN, 5]')

%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 3, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [1, 1], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [1.5, 1.5], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 4, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [2, 2], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 3, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 4.0001, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 3, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 3, ...
%!                     "samplepoints", [1.5, 2, 3, 4, 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 3, ...
%!                     "samplepoints", [1 2, 3, 4, 4.5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", 3, ...
%!                     "samplepoints", [1.5, 2, 3, 4, 4.5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [1.5, 1.5], ...
%!                     "samplepoints", [1.5, 2, 3, 4, 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [1.5, 1.5], ...
%!                     "samplepoints", [1, 2, 3, 4, 4.5]), [1, 1, 5, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmean", [1.5, 1.5], ...
%!                     "samplepoints", [1.5, 2 3, 4, 4.5]), [1, 1, 3, 5, 5])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([2, 5, 8, 10, 13, 16, 18, 22]) = [3, 4, 8, 11, 14, 17, 17, 23];
%! assert (fillmissing (x, "movmean", 3), y);
%! assert (fillmissing (x, "movmean", [1, 1]), y);
%! assert (fillmissing (x, "movmean", 3, "endvalues", "extrap"), y);
%! assert (fillmissing (x, "movmean", 3, "samplepoints", [1, 2, 3]), y);
%! y = x;
%! y([1, 6, 8, 10, 18, 20, 21]) = [4, 6, 11, 7, 15, 20, 24];
%! assert (fillmissing (x, "movmean", 3, 2), y);
%! assert (fillmissing (x, "movmean", [1, 1], 2), y);
%! assert (fillmissing (x, "movmean", 3, 2, "endvalues", "extrap"), y);
%! assert (fillmissing (x, "movmean", 3, 2, "samplepoints", [1, 2, 3, 4]), y);
%! y([1, 18]) = NaN;
%! y(6) = 9;
%! assert (fillmissing (x, "movmean", 3, 2, "samplepoints", [0, 2, 3, 4]), y);
%! y = x;
%! y([1, 2, 5, 6, 10, 13, 16, 18, 19, 20, 21, 22]) = 99;
%! y(8) = 8;
%! assert (fillmissing (x, "movmean", 3, "endvalues", 99), y);
%! y = x;
%! y([1, 2, 5, 8, 10, 13, 16, 19, 22]) = 99;
%! y([6, 18, 20, 21]) = [6, 15, 20, 24];
%! assert (fillmissing (x, "movmean", 3, 2, "endvalues", 99), y);


## Test movmedian
%!assert (fillmissing ([1, 2, 3], "movmedian", 1), [1, 2, 3])
%!assert (fillmissing ([1, 2, NaN], "movmedian", 1), [1, 2, NaN])
%!assert (fillmissing ([1, 2, 3], "movmedian", 2), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "movmedian", [1, 0]), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3]', "movmedian", 2), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN], "movmedian", 2), [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "movmedian", [1, 0]), [1, 2, 2])
%!assert (fillmissing ([1, 2, NaN], "movmedian", [1, 0]'), [1, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmedian", 2), [NaN, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmedian", [1, 0]), [NaN, 2, 2])
%!assert (fillmissing ([NaN, 2, NaN], "movmedian", [0, 1]), [2, 2, NaN])
%!assert (fillmissing ([NaN, 2, NaN], "movmedian", [0, 1.1]), [2, 2, NaN])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmedian", [3, 0]), ...
%!        [1, 1, 3, 2, 5])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmedian", 3, 1), ...
%!        [1, 2, 6; 4, 2, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmedian", 3, 2), ...
%!        [1, 2, 2; 4, 5, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], "movmedian", 3, 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmedian", 99), ...
%!        [1, 3, 3, 3, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmedian", 99, 1), ...
%!        [1, NaN, 3, NaN, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', "movmedian", 99, 1), ...
%!        [1, 3, 3, 3, 5]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "movmedian", 99, 2), ...
%!        [1, 3, 3, 3, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', "movmedian", 99, 2), ...
%!        [1, NaN, 3, NaN, 5]')

%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 3, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [1, 1], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [1.5, 1.5], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 4, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [2, 2], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 3, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 4.0001, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 1, 3, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 3, ...
%!                     "samplepoints", [1.5 2 3 4 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 3, ...
%!                     "samplepoints", [1 2 3 4 4.5]), [1, 1, NaN, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", 3, ...
%!                     "samplepoints", [1.5 2 3 4 4.5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [1.5, 1.5], ...
%!                     "samplepoints", [1.5 2 3 4 5]), [1, 1, 1, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [1.5, 1.5], ...
%!                     "samplepoints", [1 2 3 4 4.5]), [1, 1, 5, 5, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], "movmedian", [1.5, 1.5], ...
%!                     "samplepoints", [1.5 2 3 4 4.5]), [1, 1, 3, 5, 5])

%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([2, 5, 8, 10, 13, 16, 18, 22]) = [3, 4, 8, 11, 14, 17, 17, 23];
%! assert (fillmissing (x, "movmedian", 3), y);
%! assert (fillmissing (x, "movmedian", [1, 1]), y);
%! assert (fillmissing (x, "movmedian", 3, "endvalues", "extrap"), y);
%! assert (fillmissing (x, "movmedian", 3, "samplepoints", [1, 2, 3]), y);
%! y = x;
%! y([1, 6, 8, 10, 18, 20, 21]) = [4, 6, 11, 7, 15, 20, 24];
%! assert (fillmissing (x, "movmedian", 3, 2), y);
%! assert (fillmissing (x, "movmedian", [1, 1], 2), y);
%! assert (fillmissing (x, "movmedian", 3, 2, "endvalues", "extrap"), y);
%! assert (fillmissing (x, "movmedian", 3, 2, "samplepoints", [1, 2, 3, 4]), y);
%! y([1,18]) = NaN;
%! y(6) = 9;
%! assert (fillmissing (x, "movmedian", 3, 2, "samplepoints", [0, 2, 3, 4]), y);
%! y = x;
%! y([1, 2, 5, 6, 10, 13, 16, 18, 19, 20, 21, 22]) = 99;
%! y(8) = 8;
%! assert (fillmissing (x, "movmedian", 3, "endvalues", 99), y);
%! y = x;
%! y([1, 2, 5, 8, 10, 13, 16, 19, 22]) = 99;
%! y([6, 18, 20, 21]) = [6, 15, 20, 24];
%! assert (fillmissing (x, "movmedian", 3, 2, "endvalues", 99), y);

## Test movfcn
%!assert (fillmissing ([1, 2, 3], @(x,y,z) x+y+z, 2), [1, 2, 3])
## A built-in fill function, whose inputs Octave cannot count.
%!assert (fillmissing ([1, NaN, 3], @plus, [1, 0]), [1, 4, 3])
%!error <fillmissing: the fill function must return one value or as many values as the gap has elements>
%! fillmissing ([1, 2, NaN], @(x,y,z) x+y+z, 1);
%!assert (fillmissing ([1, 2, 3], @(x,y,z) x+y+z, 2), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], @(x,y,z) x+y+z, [1, 0]), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3]', @(x,y,z) x+y+z, 2), [1, 2, 3]')
%!assert (fillmissing ([1, 2, NaN], @(x,y,z) x+y+z, 2), [1, 2, 7])
%!assert (fillmissing ([1, 2, NaN], @(x,y,z) x+y+z, [1, 0]), [1, 2, 7])
%!assert (fillmissing ([1, 2, NaN], @(x,y,z) x+y+z, [1, 0]'), [1, 2, 7])
%!assert (fillmissing ([NaN, 2, NaN], @(x,y,z) x+y+z, 2), [5, 2, 7])
%!error <fillmissing: the fill function must return one value or as many values as the gap has elements>
%! fillmissing ([NaN, 2, NaN], @(x,y,z) x+y+z, [1, 0]);
%!error <fillmissing: the fill function must return one value or as many values as the gap has elements>
%! fillmissing ([NaN, 2, NaN], @(x,y,z) x+y+z, [0, 1]);
%!error <fillmissing: the fill function must return one value or as many values as the gap has elements>
%! fillmissing ([NaN, 2, NaN], @(x,y,z) x+y+z, [0, 1.1]);
%!assert (fillmissing ([1, 2, NaN, NaN, 3, 4], @(x,y,z) x+y+z, 2), ...
%!        [1, 2, 7, 12, 3, 4])
%!error <fillmissing: the fill function failed when called with empty value and location arguments>
%! fillmissing ([1, 2, NaN, NaN, 3, 4], @(x,y,z) x+y+z, 0.5);

%!function A = fillfcn (x, y, z)
%!  if (isempty (y))
%!    A = z;
%!  elseif (numel (y) == 1)
%!    A = repelem (x(1), numel (z));
%!  else
%!    A = interp1 (y, x, z, "linear", "extrap");
%!  endif
%!endfunction

## Along a dimension of length 1 a missing value is left unchanged, where
## Matlab R2024a calls the fill function with an empty window (see the
## docstring).
%!assert (fillmissing ([1, NaN, 3, NaN, 5], @fillfcn, [3, 0]), ...
%!        [1, 1, 3, NaN, 5])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], @fillfcn, 3, 1), ...
%!        [1, 2, 6; 4, 2, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], @fillfcn, 3, 2), ...
%!        [1, 2, 2; 4, 5, 6])
%!assert (fillmissing ([1, 2, NaN; 4, NaN, 6], @fillfcn, 3, 3), ...
%!        [1, 2, NaN; 4, NaN, 6])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], @fillfcn, 99), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], @fillfcn, 99, 1), ...
%!        [1, NaN, 3, NaN, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', @fillfcn, 99, 1), [1, 2, 3, 4, 5]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], @fillfcn, 99, 2), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', @fillfcn, 99, 2), ...
%!        [1, NaN, 3, NaN, 5]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], @fillfcn, 99, 3), ...
%!        [1, NaN, 3, NaN, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', @fillfcn, 99, 3), ...
%!        [1, NaN, 3, NaN, 5]')
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, 3, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, [1, 1], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, [1.5, 1.5], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, 4, ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, [2, 2], ...
%!                     "samplepoints", [1, 2, 3, 4, 5]), [1, 2, 3, 4, 5])
%!assert (fillmissing ([1, NaN, NaN, NaN, 5], @fillfcn, 3, ...
%!                     "samplepoints", [1, 2, 2.5, 3, 3.5]), ...
%!        [1, 2.6, 3.4, 4.2, 5], 10*eps)
%!assert (fillmissing ([NaN, NaN, 3, NaN, 5], @fillfcn, 99, 1), ...
%!        [NaN, NaN, 3, NaN, 5])

## A vector missing entirely is left to 'EndValues', where Matlab R2024a calls
## the fill function for it with an empty window (see the docstring).  Other
## values from Matlab R2024a.
%!test
%! x = reshape ([1:24], 3, 4, 2);
%! x([1, 2, 5, 6, 8, 10, 13, 16, 18, 19, 20, 21, 22]) = NaN;
%! y = x;
%! y([1, 2, 5, 6, 8, 10, 13, 16, 18, 22]) = [3, 3, 4, 4, 8, 11, 14, 17, 17, 23];
%! assert (fillmissing (x, @fillfcn, 3), y);
%! assert (fillmissing (x, @fillfcn, [1, 1]), y);
%! assert (fillmissing (x, @fillfcn, 3, "endvalues", "extrap"), y);
%! assert (fillmissing (x, @fillfcn, 3, "samplepoints", [1, 2, 3]), y);
%! y= x;
%! y(isnan (x)) = 99;
%! y(8) = 8;
%! assert (fillmissing (x, @fillfcn, 3, "endvalues", 99), y);
%! y = x;
%! y([1, 2, 5, 6, 8, 10, 18, 20, 21]) = [4, 11, 11, 6, 11, 7, 18, 20, 21];
%! assert (fillmissing (x, @fillfcn, 3, 2), y);
%! assert (fillmissing (x, @fillfcn, [1, 1], 2), y);
%! assert (fillmissing (x, @fillfcn, 3, 2, "endvalues", "extrap"), y);
%! assert (fillmissing (x, @fillfcn, 3, 2, "samplepoints", [1, 2, 3, 4]), y);
%! y([1, 6, 18, 21]) = [0, 9, 24, 24];
%! assert (fillmissing (x, @fillfcn, 3, 2, "samplepoints", [0, 2, 3, 4]), y);
%! y = x;
%! y([1, 2, 5, 6, 10, 13, 16, 18, 19, 20, 21, 22]) = 99;
%! y(8) = 8;
%! assert (fillmissing (x, @fillfcn, 3, "endvalues", 99), y);
%! y([6, 18, 20, 21]) = [6, 18, 20, 21];
%! y(8) = 99;
%! assert (fillmissing (x, @fillfcn, 3, 2, "endvalues", 99), y);
%! y([6, 18, 20, 21]) = 99;
%! assert (fillmissing (x, @fillfcn, 3, 3, "endvalues", 99), y);

## Test maxgap for mid and end points
%!assert (fillmissing ([1, 2, 3], "constant", 0, "maxgap", 1), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "constant", 0, "maxgap", 99), [1, 2, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "maxgap", 1), [1, NaN, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "maxgap", 1.999), ...
%!        [1, NaN, 3])
%!assert (fillmissing ([1, NaN, 3], "constant", 0, "maxgap", 2), [1, 0, 3])
%!assert (fillmissing ([1, NaN, NaN, 4], "constant", 0, "maxgap", 2), ...
%!        [1, NaN, NaN, 4])
%!assert (fillmissing ([1, NaN, NaN, 4], "constant", 0, "maxgap", 3), ...
%!        [1, 0, 0, 4])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "constant", 0, "maxgap", 2), ...
%!        [1, 0, 3, 0, 5])
%!assert (fillmissing ([NaN, 2, NaN], "constant", 0, "maxgap", 0.999), ...
%!        [NaN, 2, NaN])
%!assert (fillmissing ([NaN, 2, NaN], "constant", 0, "maxgap", 1), [0, 2, 0])
%!assert (fillmissing ([NaN, 2, NaN, NaN], "constant", 0, "maxgap", 1), ...
%!        [0, 2, NaN, NaN])
%!assert (fillmissing ([NaN, 2, NaN, NaN], "constant", 0, "maxgap", 2), ...
%!        [0, 2, 0, 0])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "maxgap", 1), ...
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "maxgap", 3), ...
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([NaN, NaN, NaN], "constant", 0, "maxgap", 999), ...
%!        [NaN, NaN, NaN])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "constant", 0, "maxgap", 2, ...
%!                     "samplepoints", [0, 1, 2, 3, 5]), [1, 0, 3, NaN, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5]', "constant", 0, "maxgap", 2, ...
%!                     "samplepoints", [0, 1, 2, 3, 5]), [1, 0, 3, NaN, 5]')
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "constant", 0, "maxgap", 2, ...
%!                     "samplepoints", [0, 2, 3, 4, 5]), [1, NaN, 3, 0, 5])
%!assert (fillmissing ([1, NaN, 3, NaN, 5; 1, NaN, 3, NaN, 5], "constant", 0, 2,
%!                     "maxgap", 2, "samplepoints", [0, 2, 3, 4, 5]), ...
%!        [1, NaN, 3, 0, 5; 1, NaN, 3, 0, 5])

## "MaxGap" on matrices with end gaps; values from Matlab R2024a
%!assert (fillmissing ([NaN, 1; 2, 3; 4, 5], "linear", "maxgap", 1), ...
%!        [0, 1; 2, 3; 4, 5])
%!assert (fillmissing ([NaN, NaN; 1, 2; 3, 4; 5, NaN], "nearest", "maxgap", 1),
%!        [1, 2; 1, 2; 3, 4; 5, 4])
%!test
%! x = [NaN, NaN, NaN; NaN, 1, 2; 3, 4, 5; 6, NaN, NaN; 7, 8, NaN];
%! y = [NaN, -2, -1; NaN, 1, 2; 3, 4, 5; 6, NaN, NaN; 7, 8, NaN];
%! [A, TF] = fillmissing (x, "linear", "maxgap", 1);
%! assert (A, y);
%! assert (TF, logical ([0, 1, 1; 0, 0, 0; 0, 0, 0; 0, 0, 0; 0, 0, 0]));

## "MaxGap" along a dimension of length 1
%!assert (fillmissing ([1, NaN, 3], "linear", 1, "maxgap", 1), [1, NaN, 3])
%!assert (fillmissing ([1; NaN; 3], "spline", 2, "maxgap", 1), [1; NaN; 3])

## End gaps are extrapolated from known values, not from a gap left unfilled
%!test
%! [A, TF] = fillmissing ([NaN; 1; NaN; 3; NaN], "linear", "maxgap", 1);
%! assert (A, [0; 1; NaN; 3; 4]);
%! assert (TF, logical ([1; 0; 0; 0; 1]));
%!assert (fillmissing ([NaN, 1, NaN, 3, NaN, NaN, NaN, 7, NaN, 9, 10], ...
%!                     "spline", "maxgap", 2), ...
%!        [0, 1, 2, 3, NaN, NaN, NaN, 7, 8, 9, 10], 16*eps)
%!assert (fillmissing ([NaN, 2, NaN, NaN, NaN, NaN, 7], "linear", "maxgap", 1),
%!        [1, 2, NaN, NaN, NaN, NaN, 7])
%!test
%! x = [NaN, NaN; 1, 2; 3, NaN; NaN, 4; 5, NaN];
%! A = fillmissing (x, "linear", "samplepoints", [0, 1, 3, 4, 7], "maxgap", 1);
%! assert (A, [0, 4/3; 1, 2; 3, NaN; NaN, 4; 5, NaN], 8*eps);

## A column with a single known value has nothing to extrapolate from
%!test
%! x = [NaN, 1; NaN, NaN; 3, 4; NaN, 6; NaN, NaN; NaN, NaN];
%! [A, TF] = fillmissing (x, "linear", "maxgap", 2);
%! assert (A, [NaN, 1; NaN, 2.5; 3, 4; NaN, 6; NaN, 8; NaN, 10]);
%! assert (TF(:,1), false (6, 1));

%!test
%! x = cat (3, [1, 2, NaN; 4, NaN, NaN], [NaN, 2, 3; 4, 5, NaN]);
%! assert (fillmissing (x, "constant", 0, "maxgap", 0.1), x);
%! y = x;
%! y([4, 7, 12]) = 0;
%! assert (fillmissing (x, "constant", 0, "maxgap", 1), y);
%! assert (fillmissing (x, "constant", 0, 1, "maxgap", 1), y);
%! y = x;
%! y([5, 7, 12]) = 0;
%! assert (fillmissing (x, "constant", 0, 2, "maxgap", 1), y);
%! y = x;
%! y([4, 5, 7]) = 0;
%! assert (fillmissing (x, "constant", 0, 3, "maxgap", 1), y);

## Test the second output.
## verify consistent with dim
%!test
%! x = cat (3, [1, 2, NaN; 4, NaN, NaN], [NaN, 2, 3; 4, 5, NaN]);
%! [~, idx] = fillmissing (x, "constant", 0, "maxgap", 1);
%! assert (idx, logical (cat (3, [0, 0, 0; 0, 1, 0], [1, 0, 0; 0, 0, 1])));
%! [~, idx] = fillmissing (x, "constant", 0, 1, "maxgap", 1);
%! assert (idx, logical (cat (3, [0, 0, 0; 0, 1, 0], [1, 0, 0; 0, 0, 1])));
%! [~, idx] = fillmissing (x, "constant", 0, 2, "maxgap", 1);
%! assert (idx, logical (cat (3, [0, 0, 1; 0, 0, 0], [1, 0, 0; 0, 0, 1])));
%! [~, idx] = fillmissing (x, "constant", 0, 3, "maxgap", 1);
%! assert (idx, logical (cat (3, [0, 0, 1; 0, 1, 0], [1, 0, 0; 0, 0, 0])));

## Verify idx matches when methods leave gaps unfilled, or when fill looks
## the same.
%!test
%! x = [NaN, 2, 3];
%! [~, idx] = fillmissing (x, "previous");
%! assert (idx, logical ([0, 0, 0]));
%! [~, idx] = fillmissing (x, "movmean", 1);
%! assert (idx, logical ([0, 0, 0]));
%! x = [1:3; 4:6; 7:9];
%! x([2, 4, 7, 9]) = NaN;
%! [~, idx] = fillmissing (x, "linear");
%! assert (idx, logical ([0, 1, 0; 1, 0, 0; 0, 0, 0]));
%! [~, idx] = fillmissing (x, "movmean", 2);
%! assert (idx, logical ([0, 0, 0; 1, 0, 0; 0, 0, 1]));
%! [A, idx] = fillmissing ([1, 2, 3, NaN, NaN], "movmean",2);
%! assert (A, [1, 2, 3, 3, NaN]);
%! assert (idx, logical ([0, 0, 0, 1, 0]));
%! [A, idx] = fillmissing ([1, 2, 3, NaN, NaN], "movmean",3);
%! assert (A, [1, 2, 3, 3, NaN]);
%! assert (idx, logical ([0, 0, 0, 1, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmedian", 2);
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, 3, NaN, NaN], "movmedian", 3);
%! assert (A, [1, 2, 3, 3, NaN]);
%! assert (idx, logical ([0, 0, 0, 1, 0]));
%! [A, idx] = fillmissing ([1, NaN, 1, NaN, 1],  @(x,y,z) z, 3);
%! assert (A, [1, 2, 1, 4, 1]);
%! assert (idx, logical ([0, 1, 0, 1, 0]));
%! [A, idx] = fillmissing ([1, NaN, 1, NaN, 1],  @(x,y,z) NaN (size (z)), 3);
%! assert (A, [1, NaN, 1, NaN, 1]);
%! assert (idx, logical ([0, 0, 0, 0, 0]));

## Test MissingLocations
%!assert (fillmissing ([1, 2, 3], "constant", 99, ...
%!                     "missinglocations", logical ([0, 0, 0])), [1, 2, 3])
%!assert (fillmissing ([1, 2, 3], "constant", 99, ...
%!                     "missinglocations", logical ([1, 1, 1])), [99, 99, 99])
%!assert (fillmissing ([1, NaN, 2, 3, NaN], "constant", 99, ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        [99, NaN, 99, 3, 99])
%!assert (fillmissing ([1, NaN, 3, NaN, 5], "constant", NaN, ...
%!                     "missinglocations", logical ([0, 1, 1, 1, 0])), ...
%!        [1, NaN, NaN, NaN, 5])
%!assert (fillmissing (["foo "; " bar"], "constant", "X", ...
%!                     "missinglocations", logical ([0, 0, 0, 0; 0, 0, 0, 0])),
%!        ["foo "; " bar"])
%!assert (fillmissing (["foo "; " bar"], "constant", "X", ...
%!                     "missinglocations", logical ([1, 0, 1, 0; 0, 1, 1, 0])),
%!        ["XoX "; " XXr"])
%!assert (fillmissing ({"foo", "", "bar"}, "constant", "X", ...
%!                     "missinglocations", logical ([0, 0, 0])), ...
%!        {"foo", "", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "constant", "X", ...
%!                     "missinglocations", logical ([1, 1, 0])), ...
%!        {"X", "X", "bar"})

## An unmarked NaN is data and spoils the fills each interpolant reaches.
## Values from Matlab R2024a.
%!test
%! A = [1, 2, NaN, 4, 5];
%! mloc = logical ([0, 1, 0, 0, 0]);
%! assert (fillmissing (A, "linear", "missinglocations", mloc), ...
%!         [1, NaN, NaN, 4, 5]);
%! assert (fillmissing (A, "spline", "missinglocations", mloc), ...
%!         [1, NaN, NaN, 4, 5]);
%! assert (fillmissing (A, "pchip", "missinglocations", mloc), ...
%!         [1, NaN, NaN, 4, 5]);
%! assert (fillmissing (A, "makima", "missinglocations", mloc), ...
%!         [1, NaN, NaN, 4, 5]);
%!test
%! A = [1, 2, 3, NaN, 5, 6];
%! mloc = logical ([0, 1, 0, 0, 0, 0]);
%! assert (fillmissing (A, "linear", "missinglocations", mloc), ...
%!         [1, 2, 3, NaN, 5, 6]);
%! assert (fillmissing (A, "spline", "missinglocations", mloc), ...
%!         [1, NaN, 3, NaN, 5, 6]);
%! assert (fillmissing (A, "pchip", "missinglocations", mloc), ...
%!         [1, NaN, 3, NaN, 5, 6]);
%! assert (fillmissing (A, "makima", "missinglocations", mloc), ...
%!         [1, NaN, 3, NaN, 5, 6]);
%!test
%! A = [1, 2, 3, 4, 5, NaN, 7, 8];
%! mloc = logical ([0, 1, 0, 0, 0, 0, 0, 0]);
%! assert (fillmissing (A, "linear", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, 7, 8]);
%! assert (fillmissing (A, "spline", "missinglocations", mloc), ...
%!         [1, NaN, 3, 4, 5, NaN, 7, 8]);
%! assert (fillmissing (A, "pchip", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, 7, 8]);
%! assert (fillmissing (A, "makima", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, 7, 8]);
%!test
%! A = [1, 2, 3, 4, 5, NaN, 7, 8];
%! mloc = logical ([0, 0, 0, 0, 0, 0, 1, 0]);
%! assert (fillmissing (A, "linear", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, NaN, 8]);
%! assert (fillmissing (A, "spline", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, NaN, 8]);
%! assert (fillmissing (A, "pchip", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, NaN, 8]);
%! assert (fillmissing (A, "makima", "missinglocations", mloc), ...
%!         [1, 2, 3, 4, 5, NaN, NaN, 8]);
%!test
%! [~, idx] = fillmissing ([1, NaN, 3, NaN, 5], "constant", NaN);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%! [~, idx] = fillmissing ([1 NaN 3 NaN 5], "constant", NaN, ...
%!                         "missinglocations", logical ([0, 1, 1, 1, 0]));
%! assert (idx, logical ([0, 1, 1, 1, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, 1, NaN], "movmean", 3.1, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmean", 2, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, 1, NaN], "movmean", 3, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmean", 3, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmedian", 2, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmedian", 3, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, 2, NaN, NaN, NaN], "movmedian", 3.1, ...
%!                         "missinglocations", logical ([0, 0, 1, 1, 0]));
%! assert (A, [1, 2, 2, NaN, NaN]);
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [A, idx] = fillmissing ([1, NaN, 1, NaN, 1], @(x,y,z) ones (size (z)), 3, ...
%!                         "missinglocations", logical ([0, 1, 0, 1, 1]));
%! assert (A, [1, 1, 1, 1, 1]);
%! assert (idx, logical ([0, 1, 0, 1, 1]));
%! [A, idx] = fillmissing ([1, NaN, 1, NaN, 1], @(x,y,z) NaN (size (z)), 3, ...
%!                         "missinglocations", logical ([0, 1, 0, 1, 1]));
%! assert (A, [1, NaN, 1, NaN, NaN]);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%!test
%! [A, idx] = fillmissing ([1, 2, 5], "movmedian", 3, ...
%!                         "missinglocations", logical ([0, 1, 0]));
%! assert (A, [1, 3, 5]);
%! assert (idx, logical ([0, 1, 0]));

## Test char and cellstr
%!assert (fillmissing (" foo bar ", "constant", "X", ...
%!                     "missinglocations", logical ([1, 0, 0, 0, 1, 0, 0, 0, 1])), ...
%!        "XfooXbarX")
%!assert (fillmissing ([" foo"; "bar "], "constant", "X", ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["Xfoo"; "barX"])
%!assert (fillmissing ([" foo"; "bar "], "next", ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["bfoo"; "bar "])
%!assert (fillmissing ([" foo"; "bar "], "next", 1, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["bfoo"; "bar "])
%!assert (fillmissing ([" foo"; "bar "], "previous", ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "baro"])
%!assert (fillmissing ([" foo"; "bar "], "previous", 1, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "baro"])
%!assert (fillmissing ([" foo"; "bar "], "nearest", ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["bfoo"; "baro"])
%!assert (fillmissing ([" foo"; "bar "], "nearest", 1, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["bfoo"; "baro"])
%!assert (fillmissing ([" foo"; "bar "], "next", 2, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["ffoo"; "bar "])
%!assert (fillmissing ([" foo"; "bar "], "previous", 2, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "barr"])
%!assert (fillmissing ([" foo"; "bar "], "nearest", 2, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        ["ffoo"; "barr"])
%!assert (fillmissing ([" foo"; "bar "], "next", 3, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "bar "])
%!assert (fillmissing ([" foo"; "bar "], "previous", 3, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "bar "])
%!assert (fillmissing ([" foo"; "bar "], "nearest", 3, ...
%!                     "missinglocations", logical ([1, 0, 0, 0; 0, 0, 0, 1])),
%!        [" foo"; "bar "])
%!assert (fillmissing ({"foo", "bar"}, "constant", "a"), {"foo", "bar"})
%!assert (fillmissing ({"foo", "bar"}, "constant", {"a"}), {"foo", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "constant", "a"), ...
%!        {"foo", "a", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "constant", {"a"}), ...
%!        {"foo", "a", "bar"})
%!assert (fillmissing ({"a", ""}, "constant", "xy"), {"a", "xy"})
%!assert (fillmissing ({"a", "", "b"}, "constant", "xyz"), {"a", "xyz", "b"})
%!assert (fillmissing ({"foo", "", "bar"}, "previous"), {"foo", "foo", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "next"), {"foo", "bar", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "nearest"), {"foo", "bar", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "previous", 2), ...
%!        {"foo", "foo", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "next", 2), {"foo", "bar", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "nearest", 2), {"foo", "bar", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "previous", 1), {"foo", "", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "previous", 1), {"foo", "", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "next", 1), {"foo", "", "bar"})
%!assert (fillmissing ({"foo", "", "bar"}, "nearest", 1), {"foo", "", "bar"})
%!assert (fillmissing ("abc ", @(x,y,z) x+y+z, 2, ...
%!                     "missinglocations", logical ([0, 0, 0, 1])), "abcj")
%!assert (fillmissing ({"foo", "", "bar"}, @(x,y,z) x(1), 3), ...
%!        {"foo", "foo", "bar"})

%!test
%! [A, idx] = fillmissing (" a b c", "constant", " ", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1, 0]));
%! assert (A, " a b c");
%! assert (idx, logical ([1, 0, 1, 0, 1, 0]));
%!test
%! [A, idx] = fillmissing (" a b c", "constant", " ");
%! assert (A, " a b c");
%! assert (idx, logical ([0, 0, 0, 0, 0, 0]));
%!test
%! [A, idx] = fillmissing ({"foo", "", "bar", ""}, "constant", "");
%! assert (A, {"foo", "", "bar", ""});
%! assert (idx, logical ([0, 0, 0, 0]));
%!test
%! [A, idx] = fillmissing ({"foo", "", "bar", ""}, "constant", {""});
%! assert (A, {"foo", "", "bar", ""});
%! assert (idx, logical ([0, 0, 0, 0]));
%!test
%! [A, idx] = fillmissing (" f o o ", @(x,y,z) repelem ("a", numel (z)), 3, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1, 0, 1]));
%! assert (A, "afaoaoa");
%! assert (idx, logical ([1, 0, 1, 0, 1, 0, 1]));
%!test
%! [A, idx] = fillmissing (" f o o ", @(x,y,z) repelem (" ", numel (z)), 3);
%! assert (A, " f o o ");
%! assert (idx, logical ([0, 0, 0, 0, 0, 0, 0]));
%!test
%! [A, idx] = fillmissing ({"", "foo", ""}, ...
%!                         @(x,y,z) repelem ({"a"}, numel (z)), 3);
%! assert (A, {"a", "foo", "a"});
%! assert (idx, logical ([1, 0, 1]));
%!test
%! [A, idx] = fillmissing ({"", "foo", ""}, ...
%!                         @(x,y,z) repelem ({""}, numel (z)), 3);
%! assert (A, {"", "foo", ""});
%! assert (idx, logical ([0, 0, 0]));

## The moving mean skips an unmarked NaN, and gives NaN if nothing is left in
## the window.  Values from Matlab R2024a.
%!test
%! A = [NaN, 5, 4, 7, 8];
%! mloc = logical ([0, 1, 0, 0, 0]);
%! assert (fillmissing (A, "movmean", 3, "missinglocations", mloc),
%!         [NaN, 4, 4, 7, 8]);
%! assert (fillmissing (A, "movmean", 3.1, "missinglocations", mloc),
%!         [NaN, 4, 4, 7, 8]);
%!test
%! A = [1, 2, 5, 6, 7];
%! mloc = logical ([0, 0, 1, 1, 1]);
%! assert (fillmissing (A, "movmean", 3, "missinglocations", mloc),
%!         [1, 2, 2, NaN, NaN]);
%! assert (fillmissing (A, "movmean", 3.1, "missinglocations", mloc),
%!         [1, 2, 2, NaN, NaN]);

## A marked value becomes NaN if the window reaches no other element, but a
## column that is marked entirely is left unchanged.  Values from Matlab R2024a.
%!test
%! A = [1, 4; 2, 5; 3, 6];
%! mloc = logical ([0, 0; 0, 1; 0, 1]);
%! assert (fillmissing (A, "movmean", 0.5, "missinglocations", mloc),
%!         [1, 4; 2, NaN; 3, NaN]);
%! [B, idx] = fillmissing (A, "movmean", 3, "missinglocations", true (3, 2));
%! assert (B, A);
%! assert (idx, false (3, 2));
%!test
%! A = [1, 4; 2, 5; 3, 6];
%! mloc = logical ([0, 0; 0, 1; 0, 1]);
%! assert (fillmissing (A, "movmedian", 0.5, "missinglocations", mloc),
%!         [1, 4; 2, NaN; 3, NaN]);
%! [B, idx] = fillmissing (A, "movmedian", 3, "missinglocations", true (3, 2));
%! assert (B, A);
%! assert (idx, false (3, 2));

## The second output marks the filled column, not the first one.
%!test
%! A = [1, 4; 2, NaN; 3, 6];
%! [B, idx] = fillmissing (A, "movmedian", 3);
%! assert (B, [1, 4; 2, 5; 3, 6]);
%! assert (idx, logical ([0, 0; 0, 1; 0, 0]));

## An Inf outside of the window does not affect the moving mean.  Values from
## Matlab R2024a.
%!test
%! A = [2, 4, NaN, 6, 8, Inf];
%! assert (fillmissing (A, "movmean", 3), [2, 4, 5, 6, 8, Inf]);
%! assert (fillmissing (A, "movmean", 3.5), [2, 4, 5, 6, 8, Inf]);
%! assert (fillmissing (A, "movmean", 3.5, "missinglocations", isnan (A)),
%!         [2, 4, 5, 6, 8, Inf]);
%! assert (fillmissing (A, "movmean", 7.5), [2, 4, Inf, 6, 8, Inf]);

## Logical and integer arrays have no standard missing value, so only what
## 'MissingLocations' marks is filled.
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), "constant", true), ...
%!        logical ([1, 0, 1, 0, 1]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), "constant", false, ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([0, 0, 0, 0, 0]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), "previous", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([1, 0, 0, 0, 0]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), "next", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([0, 0, 0, 0, 1]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), "nearest", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([0, 0, 0, 0, 0]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), ...
%!                     @(x,y,z) false (size (z)), 3), ...
%!        logical ([1, 0, 1, 0, 1]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), ...
%!                     @(x,y,z) false (size (z)), 3, ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([0, 0, 0, 0, 0]))
%!assert (fillmissing (logical ([1, 0, 1, 0, 1]), ...
%!                     @(x,y,z) false (size (z)), [2, 0], ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        logical ([0, 0, 0, 0, 0]))
%!test
%! x = logical ([1, 0, 1, 0, 1]);
%! [~, idx] = fillmissing (x, "constant", true);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%! [~, idx] = fillmissing (x, "constant", false, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, "constant", true, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, "previous", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([0, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, "next", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 0]));
%! [~, idx] = fillmissing (x, "nearest", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, @(x,y,z) false (size (z)), 3);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%! [~, idx] = fillmissing (x, @(x,y,z) false (size (z)), 3, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, @(x,y,z) false (size (z)), [2 0], ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));

%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), "constant", 0), ...
%!        int32 ([1, 2, 3, 4, 5]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), "constant", 0, ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([0, 2, 0, 4, 0]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), "previous", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([1, 2, 2, 4, 4]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), "next", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([2, 2, 4, 4, 5]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), "nearest", ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([2, 2, 4, 4, 4]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), @(x,y,z) z+10, 3), ...
%!        int32 ([1, 2, 3, 4, 5]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), @(x,y,z) z+10, 3, ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([11, 2, 13, 4, 15]))
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), @(x,y,z) z+10, [2, 0], ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([11, 2, 13, 4, 15]))
## A one-sided window leaves the gap at that end of the data with nothing to
## fill from, and the fill function is called there with empty value and
## location arguments rather than being skipped.  Values from Matlab R2024a.
%!assert (fillmissing (int32 ([1, 2, 3, 4, 5]), @(x,y,z) z+10, [0, 2], ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        int32 ([11, 2, 13, 4, 15]))
%!assert (fillmissing ([1, 2, 3, 4, 5], @(x,y,z) numel (x), [2, 0], ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        [0, 2, 2, 4, 2])
%!assert (fillmissing ([1, 2, 3, 4, 5], @(x,y,z) numel (x), [0, 2], ...
%!                     "missinglocations", logical ([1, 0, 1, 0, 1])), ...
%!        [2, 2, 2, 4, 0])
%!test
%! x = int32 ([1, 2, 3, 4, 5]);
%! [~, idx] = fillmissing (x, "constant", 0);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%! [~, idx] = fillmissing (x, "constant", 0, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, "constant", 3, ...
%!                         "missinglocations", logical ([0, 0, 1, 0, 0]));
%! assert (idx, logical ([0, 0, 1, 0, 0]));
%! [~, idx] = fillmissing (x, "previous", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([0, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, "next", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 0]));
%! [~, idx] = fillmissing (x, "nearest", ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, @(x,y,z) z+10, 3);
%! assert (idx, logical ([0, 0, 0, 0, 0]));
%! [~, idx] = fillmissing (x, @(x,y,z) z+10, 3, ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));
%! [~, idx] = fillmissing (x, @(x,y,z) z+10, [2 0], ...
%!                         "missinglocations", logical ([1, 0, 1, 0, 1]));
%! assert (idx, logical ([1, 0, 1, 0, 1]));

## Empty input is returned unchanged, as Matlab R2024a does for the first two.
%!assert (fillmissing (zeros (0, 3), "constant", [1, 2, 3]), zeros (0, 3))
%!assert (fillmissing (zeros (1, 0), "linear", "samplepoints", ...
%!                     zeros (1, 0)), zeros (1, 0))
%!assert (fillmissing (zeros (3, 0), "previous"), zeros (3, 0))

## Other data type passthrough

## Test input validation
%!error <Invalid call> fillmissing ()
%!error <Invalid call> fillmissing (1)
%!error <Invalid call> fillmissing (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13)
%!error <fillmissing: METHOD must be a character vector or a function handle>
%! fillmissing (1, 2);
%!error <fillmissing: A must be numeric, logical, character, or a cell array of character vectors>
%! fillmissing ([struct, struct], "constant", 1);
%!error <fillmissing: A must be numeric, logical, character, or a cell array of character vectors>
%! fillmissing ({1, 2}, "previous");
%!error <fillmissing: a fill function must be followed by a window size>
%! fillmissing (1, @(x,y,z) x+y+z);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, {1});
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, 1i);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, [1, 2, 3]);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, Inf);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, [1, NaN]);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, -2);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], @mean, [1, -1]);
%!error <fillmissing: the fill function must accept at least three inputs>
%! fillmissing (1, @(x) x, 1);
%!error <fillmissing: the fill function must accept at least three inputs>
%! fillmissing (1, @(x,y) x+y, 1);
%!error <fillmissing: interpolation methods are only valid for numeric input>
%! fillmissing ("a b c", "linear");
%!error <fillmissing: interpolation methods are only valid for numeric input>
%! fillmissing ({"a", "b"}, "spline");
%!error <fillmissing: the 'constant' method must be followed by a fill value>
%! fillmissing (1, "constant");
%!error <fillmissing: a text fill value for a cell array A must be a row vector>
%! fillmissing ({"a", ""}, "constant", ["ab"; "cd"]);
%!error <fillmissing: a numeric fill value cannot be empty>
%! fillmissing (1, "constant", []);
%!error <fillmissing: the fill value must be of the same class as A>
%! fillmissing (1, "constant", "a");
%!error <fillmissing: the fill value must be of the same class as A>
%! fillmissing ("a", "constant", 1);
%!error <fillmissing: the fill value must be of the same class as A>
%! fillmissing ({"foo"}, "constant", 1);
%!error <fillmissing: the fill value must be of the same class as A>
%! fillmissing (true (1, 3), "constant", {1}, ...
%!              "missinglocations", logical ([0, 1, 0]));
%!error <fillmissing: the fill value must be of the same class as A>
%! fillmissing (true (1, 3), "constant", "a", ...
%!              "missinglocations", logical ([0, 1, 0]));
%!error <fillmissing: the 'movmean' and 'movmedian' methods are only valid for numeric input>
%! fillmissing ("a b c", "movmean", 2);
%!error <fillmissing: the 'movmean' and 'movmedian' methods are only valid for numeric input>
%! fillmissing ({"a", "b"}, "movmedian", 2);
%!error <fillmissing: a moving window method must be followed by a window size>
%! fillmissing (1, "movmean");
%!error <fillmissing: a moving window method must be followed by a window size>
%! fillmissing (1, "movmedian");
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', {1});
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', 1i);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', [1, 2, 3]);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', Inf);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', [1, NaN]);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', -2);
%!error <fillmissing: the window size must be a positive scalar or two non-negative values>
%! fillmissing ([1, NaN, 3], 'movmean', [1, -1]);
%!error <fillmissing: unknown fill method 'foo'> fillmissing (1, "foo")
%!error <fillmissing: DIM must be a positive integer>
%! fillmissing ([1, NaN, 3], "next", [1, 2]);
%!error <fillmissing: DIM must be a positive integer>
%! fillmissing ([1, NaN, 3], "linear", -1);
%!error <fillmissing: DIM must be a positive integer>
%! fillmissing ([1, NaN, 3], "linear", 1.5);
%!error <fillmissing: optional arguments must be NAME, VALUE pairs>
%! fillmissing (1, "constant", 1, "samplepoints");
%!error <fillmissing: optional arguments must be NAME, VALUE pairs>
%! fillmissing (1, "constant", 1, "foo");
%!error <fillmissing: optional arguments must be NAME, VALUE pairs>
%! fillmissing (1, "constant", 1, 1, "foo");
%!error <fillmissing: parameter NAME must be a character vector>
%! fillmissing (1, "constant", 1, 2, {"abc"}, 4);
%!error <fillmissing: parameter NAME must be a character vector>
%! fillmissing (1, "constant", 1, 2, ["abc"; "def"], 4);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", {1, 2, 3});
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", "abc");
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 4>
%! fillmissing ([1, 2, 3, 4], "constant", 1, 2, "samplepoints", [1, 2; 3, 4]);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", [1, 2]);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", [3, 1, 2]);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", [1, 1, 2]);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 3>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "samplepoints", [1i, 2i, 3i]);
%!error <fillmissing: 'SamplePoints' must be a sorted, non-repeating, real vector of length 1>
%! fillmissing ([1, 2, 3], "constant", 1, 1, "samplepoints", [1, 2, 3]);
%!error <fillmissing: 'EndValues' method 'linear' is only valid for numeric input>
%! fillmissing ("abc", "next", "endvalues", "linear");
%!error <fillmissing: 'EndValues' method 'pchip' is only valid for numeric input>
%! fillmissing ({"", "a", ""}, "next", "endvalues", "pchip");
%!error <fillmissing: invalid 'EndValues' method 'foo'>
%! fillmissing (1, "constant", 1, 1, "endvalues", "foo");
%!error <fillmissing: a numeric 'EndValues' is only valid for numeric input>
%! fillmissing ("foo", "next", "endvalues", 1);
%!error <fillmissing: 'EndValues' must be numeric or a method name>
%! fillmissing (1, "constant", 1, 1, "endvalues", {"movmean"});
%!error <fillmissing: 'MissingLocations' and 'MaxGap' cannot be used together>
%! fillmissing (1, "constant", 1, 2, "maxgap", 1, "missinglocations", false);
%!error <fillmissing: 'MissingLocations' must be a logical array of the same size as A>
%! fillmissing (1, "constant", 1, 2, "missinglocations", 1);
%!error <fillmissing: 'MissingLocations' must be a logical array of the same size as A>
%! fillmissing (1, "constant", 1, 2, "missinglocations", "a");
%!error <fillmissing: 'MissingLocations' must be a logical array of the same size as A>
%! fillmissing (1, "constant", 1, 2, "missinglocations", [true, false]);
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", true);
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", "a");
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", [1, 2]);
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", -1);
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", 0);
%!error <fillmissing: 'MaxGap' must be a positive real scalar>
%! fillmissing (1, "constant", 1, 2, "maxgap", 5+1i);
%!error <fillmissing: 'MissingLocations' and 'MaxGap' cannot be used together>
%! fillmissing (1, "constant", 1, 2, "missinglocations", false, "maxgap", 1);
%!error <fillmissing: the 'replacevalues' option is only for tables, which Octave does not have>
%! fillmissing (1, "constant", 1, "replacevalues", true);
%!error <fillmissing: the 'datavariables' option is only for tables, which Octave does not have>
%! fillmissing (1, "constant", 1, "datavariables", "Varname");
%!error <fillmissing: unknown parameter 'foo'>
%! fillmissing (1, "constant", 1, 2, "foo", 4);
%!error <fillmissing: method 'linear' cannot be used with 'MissingLocations' for input of class 'logical'>
%! fillmissing (true, "linear", "missinglocations", true);
%!error <fillmissing: method 'linear' cannot be used with 'MissingLocations' for input of class 'int8'>
%! fillmissing (int8 (1), "linear", "missinglocations", true);
%!error <fillmissing: 'EndValues' method 'linear' cannot be used with 'MissingLocations' for input of class 'logical'>
%! fillmissing (true, "next", "missinglocations", true, "EndValues", "linear");
%!error <fillmissing: 'EndValues' method 'linear' cannot be used with 'MissingLocations' for input of class 'int8'>
%! fillmissing (int8 (1), "next", "missinglocations", true, "EndValues", "linear");
%!error <fillmissing: the fill value must be a scalar>
%! fillmissing ([1, 2, 3], "constant", [1, 2, 3]);
%!error <fillmissing: the fill value must be a scalar>
%! fillmissing ([1, 2, 3]', "constant", [1, 2, 3]);
%!error <fillmissing: the fill value must be a scalar>
%! fillmissing ([1, 2, 3]', "constant", [1, 2, 3], 1);
%!error <fillmissing: the fill value must be a scalar>
%! fillmissing ([1, 2, 3], "constant", [1, 2, 3], 2);
%!error <fillmissing: the fill value must be a scalar or an array of 6 elements>
%! fillmissing (randi (5, 4, 3, 2), "constant", [1, 2], 1);
%!error <fillmissing: the fill value must be a scalar or an array of 8 elements>
%! fillmissing (randi (5, 4, 3, 2), "constant", [1, 2], 2);
%!error <fillmissing: the fill value must be a scalar or an array of 12 elements>
%! fillmissing (randi (5, 4, 3, 2), "constant", [1, 2], 3);
%!error <fillmissing: 'EndValues' must be a scalar>
%! fillmissing ([1, 2, 3], "constant", 1, 2, "endvalues", [1, 2, 3]);
%!error <fillmissing: 'EndValues' must be a scalar or an array of 3 elements>
%! fillmissing ([1, 2, 3], "constant", 1, 1, "endvalues", [1, 2]);
%!error <fillmissing: 'EndValues' must be a scalar or an array of 12 elements>
%! fillmissing (randi (5,4,3,2), "constant", 1, 3, "endvalues", [1, 2]);
