classdef class_bug48682
## -*- texinfo -*-
## @deftypefn {} {} class_bug48682
## Class help.
## @end deftypefn

  methods
    ## -*- texinfo -*-
    ## @deftypefn {} {@var{obj} =} class_bug48682 (@var{x})
    ## Constructor help.
    ## @end deftypefn
    function obj = class_bug48682 (varargin)
      if (nargin > 1)
        print_usage ();
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {} {@var{n} =} length (@var{obj})
    ## Method help.
    ## @end deftypefn
    function n = length (obj, varargin)
      if (nargin > 1)
        print_usage ();
      endif
      n = 1;
    endfunction

    function nohelp (obj, varargin)
      print_usage ();
    endfunction

    function r = value (obj)
      r = 7;
    endfunction
  endmethods

  methods (Static)
    ## -*- texinfo -*-
    ## @deftypefn {} {} class_bug48682.smeth (@var{a})
    ## Static method help.
    ## @end deftypefn
    function smeth (varargin)
      if (nargin > 1)
        print_usage ();
      endif
    endfunction
  endmethods
endclassdef
