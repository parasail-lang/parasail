--  Generic formal parameters are not visible through an instance
with Ada.Text_IO; use Ada.Text_IO;
procedure Formal_Names is
   package P is
      type T is new Integer;
      Size : constant Integer := 7;
      package Helper is
         K : Integer := 9;
      end Helper;
   end P;
   generic
      type T is private;
      Size : Integer;
      with package Helper is new Ada.Text_IO.Integer_IO (<>);
   package Gen is
      N : Integer := Size;
   end Gen;
   generic
      with package G is new Gen (<>);
   procedure Use_Formals (X : G.T);

   procedure Use_Formals (X : G.T) is
      use G;
      Y : T := X;  --  Formal parameters of a formal package are visible
   begin
      Put_Line (Integer'Image (Size) & Integer'Image (N)
                & Boolean'Image (Y = X));
   end Use_Formals;

   package IIO is new Ada.Text_IO.Integer_IO (Integer);
   package I1 is new Gen (Character, 3, IIO);
   package I2 is new Gen (Boolean, 4, IIO);
   procedure Show is new Use_Formals (I1);
begin
   Show ('x');
   declare
      use P; use I1;
      X : T := 5;
      use Helper;
   begin
      Put_Line (Integer'Image (Size) & T'Image (X) & Integer'Image (N + K));
   end;
   declare
      use P; use I1; use I2;
      X : T := 6;
   begin
      Put_Line (Integer'Image (Size) & T'Image (X));
   end;
end Formal_Names;
