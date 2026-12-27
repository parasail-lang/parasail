with Ada.Text_IO; use Ada.Text_IO;
--  A case expression as the initial value of an object
procedure Case_Initial is
   type Bag is record S, T : Integer := 0; end record;
   function New_Bag (N : Integer) return Bag is (N, N);
   N : Integer := 3;
   V : Bag;
begin
   V := (case N is when 0 => New_Bag (1), when others => New_Bag (7));
   Put_Line ("assign" & V.S'Image);
   declare
      X : Bag := (if N = 0 then New_Bag (1) else (declare T : constant Bag := New_Bag (7); begin T));
      Y : Bag := (case N is when 0 => New_Bag (1), when others => New_Bag (8));
   begin
      Put_Line ("if" & X.S'Image & " case" & Y.S'Image);
   end;
end Case_Initial;
