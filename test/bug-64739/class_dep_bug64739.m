classdef class_dep_bug64739
  properties
    got = "";
  endproperties
  properties (Dependent)
    d (1,1) double
  endproperties
  methods
    function v = get.d (obj)
      v = [1, 2, 3];
    endfunction
    function obj = set.d (obj, val)
      obj.got = class (val);
    endfunction
  endmethods
endclassdef
