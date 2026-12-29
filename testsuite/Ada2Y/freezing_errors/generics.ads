package Generics is
   generic
      type T is private;
   package Of_Type is end Of_Type;

   generic
      type T;
   package Of_Incomplete is end Of_Incomplete;

   generic
      type T is private;
      Inp : in T;
   package Of_Value is end Of_Value;
end Generics;
