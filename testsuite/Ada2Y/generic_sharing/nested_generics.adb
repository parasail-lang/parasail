with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Generics is
   package Lib is
      generic
         type T is private;
         with function Image (X : T) return String;
         Mark : Character := '-';
      procedure Show (X, Y : T);
      generic
         type T is private;
      procedure Swap (X, Y : in out T);
   end Lib;
   package body Lib is
      procedure Show (X, Y : T) is
         Z : T := Y;
      begin
         Put_Line (Mark & Image (X) & Mark & Image (Z) & Boolean'Image (X = Y));
      end Show;
      procedure Swap (X, Y : in out T) is
         Old : constant T := X;
      begin
         X := Y;
         Y := Old;
      end Swap;
   end Lib;
   procedure Show_Int is new Lib.Show (Integer, Integer'Image);
   function Bool_Image (B : Boolean) return String is (if B then "yes" else "no");
   procedure Show_Bool is new Lib.Show (Boolean, Bool_Image, '*');
   procedure Swap_Int is new Lib.Swap (Integer);
   procedure Swap_Float is new Lib.Swap (Float);
   A, B : Integer;
   F : Float := 1.5; G : Float := 2.5;
begin
   A := 1; B := 2;
   Show_Int (A, B);
   Swap_Int (A, B);
   Show_Int (A, B);
   Show_Bool (True, False);
   Swap_Float (F, G);
   Put_Line (Boolean'Image (F > G));
end Nested_Generics;
