classdef json_class_access < json_class_base
  properties
    z = 1;
    a = [1, 2];
    getter = 5;
  endproperties
  properties (Access = private)
    private_prop = "private";
  endproperties
  properties (Access = protected)
    protected_prop = "protected";
  endproperties
  properties (GetAccess = private)
    get_private_prop = "private";
  endproperties
  properties (GetAccess = {?json_class_handle})
    listed_prop = "listed";
  endproperties
  properties (Hidden)
    hidden_prop = "hidden";
  endproperties
  properties (SetAccess = private)
    set_private_prop = 2;
  endproperties
  properties (Transient)
    transient_prop = 3;
  endproperties
  properties (Constant)
    constant_prop = 4;
  endproperties
  properties (Dependent)
    dependent_prop
  endproperties
  methods
    function r = get.getter (obj)
      r = 50;
    endfunction
    function r = get.dependent_prop (obj)
      r = 6;
    endfunction
    ## The access of the caller makes no difference.
    function r = encode (obj)
      r = jsonencode (obj);
    endfunction
  endmethods
endclassdef
