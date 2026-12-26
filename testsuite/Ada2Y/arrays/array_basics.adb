--  Arrays: aggregates, slices, operators, bounds

with Ada.Text_IO; use Ada.Text_IO;
procedure Array_Basics is
   type Vector is array (Natural range <>) of Integer;
   type Flags is array (1 .. 4) of Boolean;
   subtype Triple is Vector (1 .. 3);

   procedure Show (V : Vector) is
   begin
      Put (V'First'Image & " .." & V'Last'Image & ":");
      for X of V loop
         Put (X'Image);
      end loop;
      New_Line;
   end Show;

   function Reversed (V : Vector) return Vector is
      Result : Vector (V'Range);
   begin
      for I in V'Range loop
         Result (V'Last - I + V'First) := V (I);
      end loop;
      return Result;
   end Reversed;

   function Sum (V : Vector) return Integer is
     (if V'Length = 0 then 0
      else V (V'First) + Sum (V (V'First + 1 .. V'Last)));

   A : Vector (0 .. 5) := (0 => 7, 1 | 3 => 2, 4 .. 5 => 9, others => -1);
   B : Triple := (1, 2, 3);
   C : constant Vector := (10, 20) & B & 30;
   F : Flags := (True, False, True, False);
begin
   Show (A);
   Show (B);
   Show (C);
   Show (Reversed (C (C'First + 1 .. C'Last)));
   Put_Line (Sum (A)'Image & Sum (C (1 .. 0))'Image);
   A (1 .. 3) := B;
   A (2 .. 4) := A (1 .. 3);
   Show (A);
   for X of A loop
      X := X * 2;
   end loop;
   Show (A (2 .. 4));
   B := A (3 .. 5);
   Show (B);
   Put_Line (Boolean'Image (B = (4, 6, 18)) & " " & Boolean'Image (B < C)
             & " " & Boolean'Image (Vector'(1, 2) < (1, 2, 0)));
   F := F xor (True, True, False, False);
   for X of F loop
      Put (X'Image & " ");
   end loop;
   for X of Flags'(not F) loop
      Put (X'Image & " ");
   end loop;
   New_Line;
   Show ([for I in 1 .. 5 => I * I]);
   begin
      A (6) := 0;
      Put_Line ("not reached");
   exception
      when Constraint_Error => Put_Line ("no element 6");
   end;
   begin
      B := C (1 .. 2);
      Put_Line ("not reached");
   exception
      when Constraint_Error => Put_Line ("lengths differ");
   end;
end Array_Basics;
