classdef class4_bug48682
## -*- texinfo -*-
## @deftypefn {} {} class4_bug48682
## Class help.
## @end deftypefn

  methods
    ## -*- texinfo -*-
    ## @deftypefn {} {@var{obj} =} class4_bug48682 (@var{x})
    ## Constructor help.
    ## @end deftypefn
    function obj = class4_bug48682 (varargin)
      if (nargin > 1)
        print_usage ();
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {} {} meth4 (@var{obj})
    ## Method help.
    ## @end deftypefn
    function meth4 (obj, varargin)
      print_usage ();
    endfunction
  endmethods
endclassdef
