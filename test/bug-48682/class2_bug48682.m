classdef class2_bug48682
## -*- texinfo -*-
## @deftypefn {} {@var{obj} =} class2_bug48682 (@var{x})
## Class help.
## @end deftypefn

  methods
    function obj = class2_bug48682 (varargin)
      if (nargin > 1)
        print_usage ();
      endif
    endfunction
  endmethods
endclassdef
