classdef class_private_property_handle_super < handle
  properties (Access = private)
    a = 1;
  endproperties

  methods
    function val = get_super_a (obj)
      val = obj.a;
    endfunction

    function set_super_a_elem (obj, idx, val)
      obj.a(idx) = val;
    endfunction
  endmethods
endclassdef
