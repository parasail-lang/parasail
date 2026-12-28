--  Parallel loops with a chunk specification (RM 5.5)
with Ada.Text_IO; use Ada.Text_IO;
procedure Chunks is

   pragma Conflict_Check_Policy (No_Conflict_Checks);

   type Color is (Red, Green, Blue, White);
   type Grid is array (1 .. 3, Color) of Integer;

   A : array (1 .. 10) of Integer := (others => 0);
   G : Grid := (others => (others => 1));

   procedure Show (Title : String) is
   begin
      Put (Title & ":");
      for X of A loop
         Put (X'Image);
      end loop;
      New_Line;
      A := (others => 0);
   end Show;

   procedure Run (Count : Integer; Last : Integer) is
      Sum : array (0 .. 7) of Integer := (others => 0);
   begin
      parallel (Chunk in 1 .. Count) for I in 1 .. Last loop
         A (I) := Chunk;
         Sum (Chunk) := Sum (Chunk) + I;
      end loop;
      Put (Sum'Image);
      Show (Count'Image & Last'Image);
   exception
      when Program_Error =>
         Put_Line ("Program_Error for" & Count'Image & Last'Image);
   end Run;

   function Find (Value : Integer) return Integer is
   begin
      parallel (4) for I in A'Range loop
         if I = Value then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

begin
   Run (3, 10);
   Run (7, 3);
   Run (1, 10);
   Run (4, 0);
   Run (0, 10);
   Run (-1, 0);

   parallel (C in Color range Green .. Blue) for I in A'Range loop
      A (I) := Color'Pos (C);
   end loop;
   Show ("Enumeration type");

   parallel (C in G'Range) for X in Color when X /= Blue loop
      A (Color'Pos (X) + 1) := C;
   end loop;
   Show ("Filter");

   parallel (C in 1 .. 5) for X of G loop
      X := C;
   end loop;
   Put_Line (G'Image);

   parallel (2) for X of A loop
      X := X + 1;
   end loop;
   Show ("Array");

   Put_Line (Integer'Image (Find (7)) & Integer'Image (Find (11)));

   parallel (3) for I in A'Range loop
      for J in 1 .. 5 loop
         exit when J = 3;
         A (I) := J;
      end loop;
      exit when I > 10;
   end loop;
   Show ("Exit");

   Outer : for N in 1 .. 3 loop
      parallel (3) for I in A'Range loop
         exit Outer when I = 5 and N = 2;
      end loop;
      Put_Line ("Loop" & N'Image);
   end loop Outer;

   begin
      parallel (3) for I in A'Range loop
         if I = 5 then
            raise Constraint_Error with "Five";
         end if;
      end loop;
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end;

   parallel (2) do
      A (1) := 1;
   and
      A (2) := 2;
   and
      A (3) := 3;
   end do;
   Show ("Block");
end Chunks;
