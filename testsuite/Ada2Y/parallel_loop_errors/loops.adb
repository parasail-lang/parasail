with Ada.Iterator_Interfaces;
procedure Loops is
   pragma Conflict_Check_Policy (No_Conflict_Checks);

   package P with Nonblocking is
      type Cursor is new Natural;
      function Has_Element (Position : Cursor) return Boolean is
        (Position /= 0);
      package Interfaces is new Ada.Iterator_Interfaces (Cursor, Has_Element);
      function Iterate return Interfaces.Reversible_Iterator'Class
        is (raise Program_Error);
   end P;

   type Mod_8 is mod 8;
   A : array (1 .. 10) of Integer := (others => 0);
begin
   parallel (Mod_8'(3)) for I in A'Range loop
      A (I) := I;
   end loop;
   parallel (2.0) for I in A'Range loop
      A (I) := I;
   end loop;
   parallel ('x') for I in A'Range loop
      A (I) := I;
   end loop;
   parallel (C in 1.0 .. 2.0) for I in A'Range loop
      A (I) := I;
   end loop;
   parallel (C in 1 .. 3) for I in A'Range loop
      C := 1;
   end loop;
   A (1) := C;
   parallel for C in P.Iterate loop
      null;
   end loop;
   parallel for I in reverse A'Range loop
      A (I) := I;
   end loop;
   parallel (2) for X of reverse A loop
      X := 1;
   end loop;
   parallel (C in 1 .. 2) do
      A (1) := 1;
   and
      A (2) := 1;
   end do;
end Loops;
