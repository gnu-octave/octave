## A class whose isequal method compares its own object in nested cells.
classdef isequal_endless_class_68121
  methods
    function tf = isequal (varargin)
      x = isequal_endless_class_68121 ();
      for i = 1:20
        x = {x};
      endfor
      tf = isequal (x, x);
    endfunction
  endmethods
endclassdef
