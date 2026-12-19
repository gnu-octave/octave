classdef class_dotted_bug64739
  properties
    h containers.Map
    k pkg_bug64739.sub.dotted_bug64739 = pkg_bug64739.sub.dotted_bug64739 ();
    m (1,1) containers.Map {mustBeNonempty} = containers.Map ("a", 1);
    e pkg_bug64739.events.kw_bug64739 = pkg_bug64739.events.kw_bug64739 ();
  endproperties
endclassdef
