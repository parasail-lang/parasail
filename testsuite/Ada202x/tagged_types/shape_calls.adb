with Ada.Text_IO; use Ada.Text_IO;
procedure Shape_Calls is
   package P is
   type Shape is tagged record
      X : Integer := 0; Y : Integer := 9;
   end record;
   function Name (S : Shape) return String;
   procedure Move (S : in out Shape; D : Integer);
   procedure Describe (S : Shape'Class);
   type Circle is new Shape with record
      R : Integer := 5;
   end record;
   function Name (S : Circle) return String;
   end P;
   package body P is
   function Name (S : Shape) return String is ("shape");
   function Name (S : Circle) return String is ("circle");
   procedure Move (S : in out Shape; D : Integer) is
   begin
      S.X := S.X + D;
   end Move;
   procedure Describe (S : Shape'Class) is
   begin
      Put_Line (Name (S) & S.X'Image & S.Y'Image);
   end Describe;
   end P;
   use P;
   A : Shape := (1, 2); B : Circle := (X => 4, Y => 5, R => 6); 
begin
   Describe (A); Describe (B);
end Shape_Calls;
