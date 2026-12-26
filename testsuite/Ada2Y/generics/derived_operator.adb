--  A type inherits the operator that an instance of a generic declares
with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Operator is
   package P is
      type T is range -100 .. 100;
      function "+" (X : T) return T;
   end P;
   use P;
   package body P is
      function "+" (X : T) return T is begin return X + T (1); end "+";
   end P;
   generic
      type X is private; One : X; with function "+" (A, B : X) return X;
   function G (Y : X) return X;
   function G (Y : X) return X is begin return Y + One; end G;
   package Q is
      type QT is new T;
      X : QT := +0;
      function "+" is new G (QT, 2, "+");
      W : QT := +0;
   end Q;
   use Q;
   type RT is new QT;
   Z : RT := +0;
begin
   Put_Line (X'Image & W'Image & Z'Image);
end Derived_Operator;
