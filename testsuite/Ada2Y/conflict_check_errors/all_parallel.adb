--  References to global variables in parallel constructs, with the default
--  policy All_Parallel_Conflict_Checks (RM 9.10.1)
procedure All_Parallel is
   type Row is array (1 .. 4) of Integer;
   type Matrix is array (1 .. 4, 1 .. 5) of Integer;
   type Rec is record
      Items : Row := (others => 0);
      Level : Integer := 0;
   end record;
   type Recs is array (1 .. 4) of Rec;
   type Color is (Red, Green, Blue);
   type By_Color is array (Color) of Integer;
   G, H : Matrix := (others => (others => 0));
   D : Row := (others => 0);
   R : Recs;
   C : By_Color := (others => 0);
   One : Rec;
   procedure Bump (X : in out Integer) with Nonblocking is begin X := X + 1; end Bump;
   package Holder is
      Level : Integer := 0;
      procedure Set (N : Integer) with Nonblocking;
   end Holder;
   package body Holder is
      procedure Set (N : Integer) is begin Level := N; end Set;
   end Holder;
begin
   parallel for I in R'Range loop
      R (I).Level := G'Last (2) + G'Length (1) + I;   --  OK
      R (I).Items (2) := D (I);                       --  OK
      for X of R (I).Items loop
         X := X + 1;                                  --  OK
      end loop;
   end loop;
   parallel for K in Color loop
      C (K) := Color'Pos (K);                         --  OK
      Bump (C (K));                                   --  OK
   end loop;
   parallel for K in C'Range loop
      declare
         Item : Integer renames C (K);
         Old  : constant Integer := Item;
         procedure Local (V : in out Integer) with Nonblocking is
         begin
            V := V + Old;
         end Local;
      begin
         Item := Old + 1;                             --  OK
         Local (Item);                                --  OK
      end;
   end loop;
   parallel for I in D'Range when I /= 2 loop
      declare
         Mine : constant Integer := I;
      begin
         D (Mine) := 1;                               --  ERROR
      end;
   end loop;
   parallel for I in D'Range when One.Level = 0 loop  --  ERROR
      D (I) := Holder.Level;                      --  ERROR
      D (I + 0) := 1;                                 --  ERROR
   end loop;
   parallel for I in 1 .. 4 loop
      parallel for J in 1 .. 5 loop
         G (I, J) := 1;                               --  OK
         H (I, 1) := G (J, I);      --  ERROR
      end loop;
   end loop;
end All_Parallel;
