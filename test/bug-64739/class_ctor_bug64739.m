classdef class_ctor_bug64739
  properties
    p (1,1) double
  endproperties
  methods
    function obj = class_ctor_bug64739 (v)
      obj.p = v;
    endfunction
  endmethods
endclassdef
