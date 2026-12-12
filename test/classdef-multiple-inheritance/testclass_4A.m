classdef testclass_4A
  properties (Access = private)
    testprop = 'private';
  endproperties

  methods
    function val = get_private_testprop (obj)
      val = obj.testprop;
    endfunction
  endmethods
endclassdef
