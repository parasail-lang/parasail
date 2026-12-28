--  Known conflicts in parallel constructs (RM 9.10.1)
pragma Conflict_Check_Policy (Known_Conflict_Checks);
procedure Known_Parallel is
   type Row is array (1 .. 4) of Integer;
   type Pair is record
      Left, Right : Integer := 0;
      Items : Row := (others => 0);
   end record;
   D : Row := (others => 0);
   P : Pair;
   A, B, C, K : Integer := 1;
   Last : constant Integer := A;      --  not static
   V : Integer := 0 with Volatile;
   Done : Boolean := False with Atomic;
   First : Integer renames D (1);

   procedure Each (Process : not null access procedure (N : Integer))
     with Parallel_Iterator, Nonblocking;
   procedure Each (Process : not null access procedure (N : Integer)) is
   begin
      parallel for I in 1 .. 4 loop
         Process (I);
      end loop;
   end Each;
   procedure Bump (X : in out Integer) with Parallel_Calls, Nonblocking is
   begin
      X := X + 1;
   end Bump;
begin
   parallel for I in 1 .. 4 loop
      D (I) := A + P.Left;
      D (K) := 1;                       --  K might change
      D (Last) := I;                    --  ERROR
      First := I;                       --  ERROR
      P.Items (I) := I;
      P.Items := D;                     --  ERROR
      Bump (B);
   end loop;
   parallel for (N) of Each loop
      D (N) := N;
      A := N;                           --  ERROR
   end loop;
   parallel do
      P.Left := 1;
      A := 1;
      D (1) := 0;
      B := A;
   and
      P.Right := P.Left;                --  ERROR
      D (Last) := 2;
      C := 1;
   and
      P.Items (2) := First;             --  ERROR
      B := P.Items (3);                 --  ERROR
      P := (1, 2, D);                   --  ERROR
      C := 2;                           --  ERROR
   end do;
   parallel do
      V := 3;
      Done := True;
   and
      if Done then
         A := V;
      end if;
   end do;
   parallel do
      if Done then
         V := 3;                        --  Done is not updated
      end if;
   and
      A := V;                           --  ERROR
      Done := True;
   end do;
   parallel for I in 1 .. 2 loop
      parallel do
         D (I) := 1;
      and
         D (I + 2) := 2;
         A := I;                        --  ERROR
      end do;
   end loop;
end Known_Parallel;
