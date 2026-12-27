classdef json_class_builtin < handle
  properties
    v = 1;
  endproperties
  methods
    function r = jsonencode (obj, varargin)
      r = strrep (builtin ("jsonencode", obj, varargin{:}), '"v"', '"w"');
    endfunction
  endmethods
endclassdef
