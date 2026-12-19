classdef class_private_property_other
  properties (Access = private)
    a = 4;
  endproperties

  methods
    function val = get_other_a (obj)
      val = obj.a;
    endfunction

    function obj = set_other_a (obj, val)
      obj.a = val;
    endfunction
  endmethods
endclassdef
