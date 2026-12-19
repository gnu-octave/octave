classdef conv_bug64739
  properties
    w = 5;
  endproperties
  methods
    function b = base_bug64739 (obj)
      b = base_bug64739 ();
      b.x = obj.w;
    endfunction
  endmethods
endclassdef
