classdef class_private_property_super
  properties (Access = private)
    a = 1;
  endproperties

  methods
    function val = get_super_a (obj)
      val = obj.a;
    endfunction

    function obj = set_super_a (obj, val)
      obj.a = val;
    endfunction

    function obj = set_super_a_elem (obj, idx, val)
      obj.a(idx) = val;
    endfunction
  endmethods
endclassdef
