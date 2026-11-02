classdef isequal_inherited_class_68121 < isequal_accessor_class_68121
  properties
    child_value
  endproperties

  methods
    function obj = isequal_inherited_class_68121 (stored, private_stored,
                                                  child_value)
      obj = obj@isequal_accessor_class_68121 (stored, private_stored);
      obj.child_value = child_value;
    endfunction
  endmethods
endclassdef
