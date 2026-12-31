with Ada.Text_IO; use Ada.Text_IO;
procedure Hiding is
   type Proc is access procedure (N : Integer);
   procedure Run (N : Integer) is begin Put_Line ("outer" & N'Image); end Run;
   function "+" (L, R : Integer) return Integer is (Standard."-" (L, R));

   package Visible is
      procedure Show (N : Integer);
      procedure Run (N : Integer);
   end Visible;
   package body Visible is
      procedure Show (N : Integer) is begin Put_Line ("visible" & N'Image); end Show;
      procedure Run (N : Integer) is begin Put_Line ("visible run" & N'Image); end Run;
   end Visible;
   use Visible;
   procedure Show (N : Integer) is begin Put_Line ("local" & N'Image); end Show;
   procedure Show_2 (N : Integer) renames Show;
   procedure Show_3 (N : Integer) renames Visible.Show;
   P1 : Proc := Show'Access; P2 : Proc := Visible.Show'Access;

   procedure Nested is
      procedure Run (N : Integer) is begin Put_Line ("inner" & N'Image); end Run;
      procedure Inner_Run (N : Integer) renames Run;
      procedure Outer_Run (N : Integer) renames Hiding.Run;
      type Local_Proc is access procedure (N : Integer);
      P : Local_Proc := Run'Access; Q : Local_Proc := Hiding.Run'Access;
   begin
      Inner_Run (1); Outer_Run (2); P (3); Q (4);
   end Nested;

   generic
      type T is private;
      with procedure Run (N : T);
      with function "+" (L, R : Integer) return Integer;
      with procedure Two (Left, Right : T);
   package G is
      generic
         with procedure Inner (N : T);
         with function Add (L, R : Integer) return Integer;
      procedure Repeat (N : T; K : Integer);
      procedure Go (N : T);
      procedure Q (N : T);
      procedure R (N : T);
      procedure Two_1 (Left, Right : T);
      function F (N : T) return Integer;
   private
      procedure Own (N : T);
      procedure Q (N : T) renames Own;
      procedure R (N : T) is null;
      procedure Own_Two (L, R : T);
      procedure Two_1 (Left, Right : T) renames Own_Two;
      function F (N : T) return Integer is (7);
   end G;
   package body G is
      procedure Own (N : T) is begin Run (N); end Own;
      procedure Own_Two (L, R : T) is begin Two (R, L); end Own_Two;
      procedure Repeat (N : T; K : Integer) is
      begin
         Inner (N); Put_Line (Integer'Image (Add (K, 1)));
      end Repeat;
      procedure Do_Repeat is new Repeat (Run, "+");
      procedure Go (N : T) is begin Do_Repeat (N, 10); end Go;
   end G;
   procedure R (N : Integer) is begin Put_Line ("formal" & N'Image); end R;
   procedure Two (L, R : Integer) is begin Put_Line ("two" & L'Image & R'Image); end Two;
   function Times (L, R : Integer) return Integer is (L * R * 5);
   package I is new G (Integer, R, Times, Two);
begin
   Show_2 (1); Show_3 (2); P1 (3); P2 (4);
   Nested;
   I.Go (5); I.Q (6); I.R (7); I.Two_1 (8, 9); Put_Line (I.F (1)'Image);
end Hiding;
