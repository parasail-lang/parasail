--  An aggregate with "others" for a generic formal object of mode "in out",
--  which takes the bounds of the actual, RM 4.3.3 (11/5), 12.4 (9)
with Ada.Text_IO; use Ada.Text_IO;
procedure Formal_Array_Object is
   type List is array (Positive range <>) of Integer;
   type Row_List is array (Positive range <>) of List (1 .. 2);

   generic
      Obj  : in out List;
      Rows : in out Row_List;
      Text : in out String;
   procedure Increment;

   procedure Increment is
   begin
      Obj := (others => Obj (Obj'First) + 1);
      Rows := (others => (others => Rows (Rows'First) (1) + 1));
      Text := (others => '-');
   end Increment;

   L : List (5 .. 7) := (others => 1);
   R : Row_List (2 .. 3) := (others => (1, 2));
   S : String (3 .. 6) := "abcd";

   procedure Inc is new Increment (L, R, S);
begin
   Inc;
   Put_Line (L'First'Image & L'Last'Image & L (7)'Image);
   Put_Line (R'First'Image & R'Last'Image & R (3) (2)'Image);
   Put_Line (S'First'Image & S'Last'Image & " " & S);
end Formal_Array_Object;
