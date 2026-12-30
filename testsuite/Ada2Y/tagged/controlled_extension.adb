--  Default values of extensions with discriminants and controlled components
with Ada.Finalization;
with Ada.Text_IO;
procedure Controlled_Extension is
   package P is
      type Inner is new Ada.Finalization.Controlled with record
         N : Integer := 3;
      end record;
      type T (B : Integer) is
        new Ada.Finalization.Limited_Controlled with record
         A : Integer := 1;
         M : Inner;
      end record;
   end P;
   X : P.T (5);
begin
   Ada.Text_IO.Put_Line (X.B'Image & X.A'Image & X.M.N'Image);
end Controlled_Extension;
