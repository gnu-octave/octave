classdef class5_bug48682
## -*- texinfo -*-
## @deftypefn {} {} pkg_bug48682.class5_bug48682
## Class help.
## @end deftypefn

  methods
    ## -*- texinfo -*-
    ## @deftypefn {} {@var{obj} =} pkg_bug48682.class5_bug48682 (@var{x})
    ## Constructor help.
    ## @end deftypefn
    function obj = class5_bug48682 (varargin)
      if (nargin > 1)
        print_usage ();
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {} {} meth5 (@var{obj})
    ## Method help.
    ## @end deftypefn
    function meth5 (obj, varargin)
      print_usage ();
    endfunction
  endmethods
endclassdef
