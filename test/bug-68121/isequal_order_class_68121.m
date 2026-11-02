classdef isequal_order_class_68121
  properties
    value
  endproperties

  methods
    function obj = isequal_order_class_68121 (value)
      obj.value = value;
    endfunction

    function tf = isequal (lhs, rhs)
      tf = isnumeric (lhs) && isscalar (lhs) && lhs == 5 ...
           && isa (rhs, "isequal_order_class_68121");
    endfunction

    function tf = isequaln (lhs, rhs)
      tf = isnumeric (lhs) && isscalar (lhs) && lhs == 5 ...
           && isa (rhs, "isequal_order_class_68121");
    endfunction
  endmethods
endclassdef
