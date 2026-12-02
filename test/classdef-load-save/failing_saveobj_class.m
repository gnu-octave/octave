classdef failing_saveobj_class
  properties
    a = 1;
  endproperties
  methods
    function s = saveobj (obj)
      error ("failing_saveobj_class: saveobj failed");
    endfunction
  endmethods
endclassdef
