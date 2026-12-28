--  What a parallel construct can't contain (RM 9.5)
with Ada.Containers.Vectors;
with Ada.Text_IO;
procedure Parallel_Constructs is
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   type Action is access procedure (N : Integer);
   type Free_Action is access procedure (N : Integer) with Nonblocking;

   task Server is
      entry Ask;
   end Server;
   task body Server is
   begin
      accept Ask;
   end Server;

   procedure Work (N : Integer) is null;
   procedure Free_Work (N : Integer) is null with Nonblocking;
   function Twice (N : Integer) return Integer is (2 * N) with Nonblocking;

   procedure Each (Process : not null access procedure (N : Integer))
     with Parallel_Iterator;
   procedure Free_Each (Process : not null access procedure (N : Integer))
     with Parallel_Iterator, Nonblocking;
   procedure Each (Process : not null access procedure (N : Integer)) is
   begin
      Process (1);
   end Each;
   procedure Free_Each (Process : not null access procedure (N : Integer)) is
   begin
      parallel for I in 1 .. 3 loop
         Process (I);
      end loop;
   end Free_Each;

   procedure Test (A : Action; F : Free_Action) is
      V : Vectors.Vector := [1, 2, 3];
      R : array (1 .. 3) of Integer;
   begin
      parallel for I in 1 .. 3 loop
         R (I) := Twice (I);
         Free_Work (I);
         Work (I);                                   --  blocks
         A (I);                                      --  blocks
         F (I);
         declare
            procedure Local is null;
         begin
            Local;                                   --  blocks
            Server.Ask;                              --  blocks
         end;
      end loop;
      parallel do
         Ada.Text_IO.Put_Line ("A");                 --  blocks
      and
         delay 1.0;                                  --  blocks
         for I in 1 .. 2 loop
            Work (I);                                --  blocks
         end loop;
      end do;
      parallel for X of V loop
         Work (X);                                   --  blocks
      end loop;
      parallel for (N) of Free_Each loop
         Work (N);                                   --  blocks
      end loop;
      parallel for (N) of Each loop                  --  blocks
         Free_Work (N);
      end loop;
      Work (1);
   end Test;
begin
   null;
end Parallel_Constructs;
