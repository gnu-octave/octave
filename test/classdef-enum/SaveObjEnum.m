classdef SaveObjEnum
  enumeration
    A
    B
  endenumeration

  methods
    function s = saveobj (obj)
      error ("SaveObjEnum: saveobj called");
    endfunction
  endmethods

  methods (Static)
    function obj = loadobj (s)
      error ("SaveObjEnum: loadobj called");
    endfunction
  endmethods
endclassdef
