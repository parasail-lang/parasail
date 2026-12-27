--  Integer_Literal and Real_Literal (4.2.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Numbers is
   package Pkg is
      type Number is private
        with Integer_Literal => From_Int, Real_Literal => From_Real;
      function From_Int (Text : String) return Number;
      function From_Real (Text : String) return Number;
      function From_Real (Num, Den : String) return Number;
      function "+" (Left, Right : Number) return Number;
      function "-" (Right : Number) return Number;
      function Image (N : Number) return String;
   private
      type Number is record
         Text : String (1 .. 40) := (others => ' ');
         Last : Natural := 0;
      end record;
   end Pkg;
   package body Pkg is
      function Make (S : String) return Number is
      begin
         return Result : Number do
            Result.Text (1 .. S'Length) := S;
            Result.Last := S'Length;
         end return;
      end Make;
      function From_Int (Text : String) return Number is
        (Make ("I:" & Text));
      function From_Real (Text : String) return Number is
        (Make ("R:" & Text));
      function From_Real (Num, Den : String) return Number is
        (Make ("Q:" & Num & "/" & Den));
      function Image (N : Number) return String is (N.Text (1 .. N.Last));
      function "+" (Left, Right : Number) return Number is
        (Make ("(" & Image (Left) & "+" & Image (Right) & ")"));
      function "-" (Right : Number) return Number is
        (Make ("-" & Image (Right)));
   end Pkg;
   use Pkg;

   Big   : constant := 2 ** 80;
   Third : constant := 1.0 / 3.0;
   One   : constant := 1;

   type Pair is record
      Left, Right : Number := 0;
   end record;
   type List is array (Positive range <>) of Number;

   Yes : constant Boolean := Integer'Value ("1") = 1;
   N : Number := 007;
   P : Pair := (1, 2.5);
   L : constant List := (1, 2, 3.5);
   Default : Pair;

   procedure Show (N : Number := 99) is
   begin
      Put_Line (Image (N));
   end Show;
begin
   Show;
   Show (N);
   Show (1_000);
   Show (12E+3);
   Show (16#FF#);
   Show (2#1.01#E2);
   Show (3.140_0);
   Show (Big);
   Show (Third);
   Show (One);
   Show (-5);
   Show (N + 1);
   Show (1 + N);
   Show (Number'(6));
   Show (P.Left);
   Show (P.Right);
   Show (Default.Left);
   for E of L loop
      Show (E);
   end loop;
   N := (if Yes then 8 else 9);
   Show (N);
   N := (case Yes is when True => 1.0, when False => 2.0);
   Show (N);
   P := (P with delta Right => 77);
   Show (P.Right);
end Numbers;
