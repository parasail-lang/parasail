with Ada.Text_IO; use Ada.Text_IO;
procedure Private_Components is
   --  Visible types with components of a private type that is completed later
   package Q is
      type Root is tagged record
         A : Integer := 3;
      end record;
   end Q;

   package P is
      type Hidden is private;
      type Extension is new Q.Root with record
         H : Hidden;
      end record;
      type Plain is record
         H : Hidden;
         E : Extension;
      end record;
      function Value (X : Hidden) return Integer;
   private
      type Hidden is record
         E : Natural := 7;
      end record;
      function Value (X : Hidden) return Integer is (X.E);
   end P;

   X : P.Extension;
   Y : P.Plain;
begin
   Put_Line (X.A'Image & P.Value (X.H)'Image);
   Put_Line (P.Value (Y.H)'Image & Y.E.A'Image & P.Value (Y.E.H)'Image);
end Private_Components;
