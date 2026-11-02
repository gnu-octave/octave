classdef isequal_accessor_class_68121
  properties
    stored
  endproperties

  properties (GetAccess = private, SetAccess = private)
    private_stored
  endproperties

  properties (Dependent)
    derived
  endproperties

  methods
    function obj = isequal_accessor_class_68121 (stored, private_stored)
      obj.stored = stored;
      obj.private_stored = private_stored;
    endfunction

    function value = get.stored (obj)
      value = round (obj.stored);
    endfunction

    function value = get.derived (obj)
      error ("isequal_accessor_class_68121: dependent getter called");
    endfunction
  endmethods
endclassdef
