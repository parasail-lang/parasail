--  Parameter modes, defaults, named parameters, overloading, recursion,
--  nested subprograms and access to subprograms
with Ada.Text_IO; use Ada.Text_IO;
procedure Parameters is
   procedure Swap (X, Y : in out Integer) is
      T : constant Integer := X;
   begin
      X := Y;
      Y := T;
   end Swap;

   procedure Divide (N, D : Integer; Quotient, Remainder : out Integer) is
   begin
      Quotient := N / D;
      Remainder := N rem D;
   end Divide;

   function Image (X : Integer; Width : Natural := 5; Fill : Character := '.')
     return String
   is
      S : constant String := X'Image;
      Result : String (1 .. Width) := (others => Fill);
   begin
      Result (Width - S'Length + 2 .. Width) := S (2 .. S'Last);
      return Result;
   end Image;

   function Image (B : Boolean) return String is (if B then "yes" else "no");

   function Ackermann (M, N : Natural) return Natural is
     (if M = 0 then N + 1
      elsif N = 0 then Ackermann (M - 1, 1)
      else Ackermann (M - 1, Ackermann (M, N - 1)));

   function Even (N : Natural) return Boolean;
   function Odd (N : Natural) return Boolean is (N /= 0 and then Even (N - 1));
   function Even (N : Natural) return Boolean is (N = 0 or else Odd (N - 1));

   type Real_Function is access function (X : Integer) return Integer;
   function Square (X : Integer) return Integer is (X * X);
   function Negate (X : Integer) return Integer is (-X);
   Table : constant array (1 .. 2) of Real_Function :=
     (Square'Access, Negate'Access);

   procedure Each
     (First, Last : Integer; Action : not null access procedure (I : Integer))
   is
   begin
      for I in First .. Last loop
         Action (I);
      end loop;
   end Each;

   Sum : Integer := 0;
   procedure Add (I : Integer) is begin Sum := Sum + I; end Add;

   A : Integer := 17;
   B : Integer := 5;
begin
   Swap (A, B);
   Put_Line (A'Image & B'Image);
   Divide (D => A, N => B, Quotient => A, Remainder => B);
   Put_Line (A'Image & B'Image);
   Put_Line (Image (42) & Image (42, Fill => '0') & Image (7, 3) &
             Image (Width => 2, X => 1) & Image (A > B));
   Put_Line (Ackermann (2, 3)'Image & Even (10)'Image & Odd (7)'Image);
   for F of Table loop
      Put (F (12)'Image & F.all (3)'Image);
   end loop;
   New_Line;
   Each (1, 10, Add'Access);
   Put_Line (Sum'Image);
end Parameters;
