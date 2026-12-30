classdef class_logical_result
  properties
    val = true;
  endproperties
  methods
    function obj = class_logical_result (val)
      obj.val = val;
    endfunction
    function r = logical (obj)
      r = [obj.val];
    endfunction
  endmethods
endclassdef
