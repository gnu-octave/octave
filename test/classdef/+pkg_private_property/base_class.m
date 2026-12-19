classdef base_class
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
  endmethods
endclassdef
