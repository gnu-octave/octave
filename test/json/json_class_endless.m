classdef json_class_endless
  properties (Dependent)
    next
  endproperties
  methods
    function r = get.next (obj)
      r = json_class_endless ();
    endfunction
  endmethods
endclassdef
