classdef isequal_get_method_sub_68121 < isequal_get_method_class_68121
  properties (Access = private)
    value
  endproperties

  methods
    function obj = isequal_get_method_sub_68121 (base_value, other, value)
      obj@isequal_get_method_class_68121 (base_value, other);
      obj.value = value;
    endfunction

    function value = get.value (obj)
      value = floor (obj.value);
    endfunction
  endmethods
endclassdef
