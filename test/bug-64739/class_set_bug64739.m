classdef class_set_bug64739
  properties
    got = "";
    v (1,1) double = 1;
    w (1,1) double = 1;
    x (1,1) double = 1;
    y = 1;
  endproperties
  methods
    function obj = set.v (obj, val)
      obj.got = class (val);
      obj.v = val;
    endfunction
    function obj = set.w (obj, val)
      obj.w = [val, val];
    endfunction
    function obj = set.y (obj, val)
      obj.x = [val, val];
      obj.y = val;
    endfunction
  endmethods
endclassdef
