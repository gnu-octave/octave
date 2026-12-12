classdef class_immutable_property_super
  properties (GetAccess = private, SetAccess = immutable)
    a = 1;
  endproperties

  methods
    function obj = class_immutable_property_super (val)
      if (nargin > 0)
        obj.a = val;
      endif
    endfunction

    function val = get_super_a (obj)
      val = obj.a;
    endfunction
  endmethods
endclassdef
