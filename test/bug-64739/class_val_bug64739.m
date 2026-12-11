classdef class_val_bug64739
  properties
    D double
    S (1,1) double
    R (1,3) double
    RC (1,:) double
    C (:,1) double
    M (2,2) double
    P (2,:) double
    I8 int8
    L logical
    Ch char
    Ce cell
    Sr struct
    En enum_bug64739
    Ob base_bug64739
    Mp containers.Map
    Lab {mustBeMember(Lab, {'High', 'Medium', 'Low'})} = 'Low';
    Two {mustBeInteger, mustBePositive} = 1;
    Gt {mustBeGreaterThan(Gt, 2)} = 3;
    Ord (1,1) double {mustBePositive} = 1;
    Lc {local_check_bug64739} = 1;
  endproperties
endclassdef

function local_check_bug64739 (x)
  if (x < 0)
    error ("local_check_bug64739: negative value");
  endif
endfunction
