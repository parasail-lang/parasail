--  Protected types with progenitors: which operations implement
--  the inherited subprograms, RM 9.4 (11.1/3)
with Ada.Text_IO; use Ada.Text_IO;
procedure Protected_Types is

   package Stores is
      type Store is limited interface;
      procedure Put (S : in out Store; X : Integer) is abstract;
      procedure Put (S : in out Store; X : String) is abstract;
      function Total (S : Store) return Integer is abstract;
      procedure Put_Twice (S : in out Store'Class; X : Integer);

      type Named is synchronized interface;
      function Name (N : Named) return String is abstract;

      type Named_Store is synchronized interface and Store and Named;
      procedure Swap (S : in out Named_Store; X, Y : in out Integer)
        is abstract;
   end Stores;
   package body Stores is
      procedure Put_Twice (S : in out Store'Class; X : Integer) is
      begin
         S.Put (X);
         Put (S, X);
      end Put_Twice;
   end Stores;
   use Stores;

   package Cells is
      protected type Cell (Start : Integer) is new Named_Store with
         procedure Put (X : Integer);
         procedure Put (X : String);
         function Total return Integer;
         function Name return String;
         entry Swap (X, Y : in out Integer);
         procedure Extra (X : Integer);     --  implements nothing
      private
         Sum : Integer := Start;
      end Cell;
   end Cells;
   package body Cells is
      protected body Cell is
         procedure Put (X : Integer) is
         begin
            Sum := Sum + X;
         end Put;
         procedure Put (X : String) is
         begin
            Sum := Sum + X'Length;
         end Put;
         function Total return Integer is (Sum);
         function Name return String is ("cell" & Start'Image);
         entry Swap (X, Y : in out Integer) when Sum > 0 is
            Old_X : constant Integer := X;
         begin
            X := Y;
            Y := Old_X;
         end Swap;
         procedure Extra (X : Integer) is
         begin
            Sum := X;
         end Extra;
      end Cell;
   end Cells;

   generic
      type S (<>) is limited new Store with private;
   procedure Fill (X : in out S);
   procedure Fill (X : in out S) is
   begin
      Put (X, 1000);
      X.Put ("four");
      Put_Line ("fill" & Total (X)'Image);
   end Fill;
   procedure Fill_Cell is new Fill (Cells.Cell);

   procedure Show (S : in out Store'Class) is
   begin
      Put_Twice (S, 5);
      S.Put ("abc");
      Put ("total" & S.Total'Image);
      if S in Named'Class then
         Put (" named " & Name (Named'Class (S)));
      end if;
      New_Line;
   end Show;

   C : Cells.Cell (100);
   A, B : Integer;
begin
   Show (C);
   Cells.Put (C, 7);
   Cells.Put (C, X => "xy");
   C.Extra (1);
   Put_Line ("after C.Extra" & C.Total'Image);
   A := 1;
   B := 2;
   Swap (Named_Store'Class (C), A, B);
   Put_Line ("swapped" & A'Image & B'Image);
   Fill_Cell (C);
end Protected_Types;
