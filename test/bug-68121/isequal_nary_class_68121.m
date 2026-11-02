classdef isequal_nary_class_68121
  methods
    function tf = isequal (varargin)
      tf = (nargin == 3 && isnumeric (varargin{1}));
    endfunction

    function tf = isequaln (varargin)
      tf = (nargin == 3 && isnumeric (varargin{1}));
    endfunction
  endmethods
endclassdef
