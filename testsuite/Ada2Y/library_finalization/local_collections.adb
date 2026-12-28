with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
--  Allocated objects whose type is declared in a subprogram are finalized
--  when it is left, since Finalize can refer to its variables
procedure Local_Collections is
   Err : exception;

   type Global is new Ada.Finalization.Limited_Controlled with record
      N : Integer := 0;
   end record;
   overriding procedure Finalize (X : in out Global);
   type Global_Ptr is access Global;
   G : Global_Ptr;

   overriding procedure Finalize (X : in out Global) is
   begin
      Put_Line ("global" & X.N'Image);
   end Finalize;

   procedure Inner (Depth : Natural; Fail : Boolean) is
      Count : Integer := 0;

      package P is
         type Local is new Ada.Finalization.Controlled with record
            N : Integer := 0;
         end record;
         overriding procedure Finalize (X : in out Local);
         type Pair is record
            A, B : Local;
         end record;
      end P;
      package body P is
         overriding procedure Finalize (X : in out Local) is
         begin
            Count := Count + 1;
            Put_Line ("local" & Depth'Image & X.N'Image & Count'Image);
         end Finalize;
      end P;

      type Local_Ptr is access P.Local;
      type Class_Ptr is access P.Local'Class;
      type Pair_Ptr is access P.Pair;
      procedure Free is
        new Ada.Unchecked_Deallocation (P.Local, Local_Ptr);
      A, B : Local_Ptr;
      C : Class_Ptr;
      D : Pair_Ptr;
   begin
      if Depth = 1 then
         A := new P.Local;
         A.N := 1;
         B := new P.Local;
         B.N := 2;
         Free (A);
      elsif Depth = 2 then
         C := new P.Local;
         C.N := 3;
      else
         D := new P.Pair;
         D.A.N := 4;
         D.B.N := 5;
      end if;
      G := new Global;
      G.N := Depth;
      if Depth < 3 then
         Inner (Depth + 1, Fail);
         Put_Line ("back in" & Depth'Image);
      elsif Fail then
         raise Err;
      end if;
   end Inner;
begin
   Inner (1, Fail => False);
   Put_Line ("---");
   begin
      Inner (1, Fail => True);
   exception
      when Err => Put_Line ("handled");
   end;
   Put_Line ("end");
end Local_Collections;
