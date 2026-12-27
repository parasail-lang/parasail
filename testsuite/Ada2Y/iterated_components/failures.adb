with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
with Ada.Containers.Vectors;
--  An exception while an aggregate is built by a loop.  All the controlled
--  objects have to be finalized: Live is their number.
procedure Failures is
   Live : Integer := 0;
   Oops : exception;
   package P is
      type C is new Ada.Finalization.Controlled with record
         N : Integer := 0;
      end record;
      overriding procedure Initialize (X : in out C);
      overriding procedure Adjust (X : in out C);
      overriding procedure Finalize (X : in out C);
      function Make (N : Integer) return C;
   end P;
   package body P is
      procedure Initialize (X : in out C) is begin Live := Live + 1; end Initialize;
      procedure Adjust (X : in out C) is begin Live := Live + 1; end Adjust;
      procedure Finalize (X : in out C) is begin Live := Live - 1; end Finalize;
      function Make (N : Integer) return C is
      begin
         if N = 4 then
            raise Oops;
         end if;
         return R : C do R.N := N; end return;
      end Make;
   end P;
   type Cs is array (Positive range <>) of P.C;
   type Vec is array (Positive range <>) of Integer;
   package Vs is new Ada.Containers.Vectors (Positive, P.C, P."=");
   procedure Test (Name : String; T : Vec) is
      procedure Check (What : String) is
      begin
         Put_Line (Name & " " & What & Live'Image);
         Live := 0;
      end Check;
   begin
      begin
         declare
            A : Cs := [for X of T => P.Make (X)];
         begin
            Put_Line (A'Length'Image & Live'Image);
         end;
         Check ("iterator:");
      exception
         when Oops => Check ("iterator, exception:");
      end;
      begin
         declare
            A : Cs := (for I in 1 | 3 => P.Make (T (I)), for I in 2 => P.Make (T (I)));
         begin
            Put_Line (A'Length'Image & Live'Image);
         end;
         Check ("choices:");
      exception
         when Oops => Check ("choices, exception:");
      end;
      begin
         declare
            A : Cs (1 .. 3) := (for I in 2 => P.Make (T (I)), for I in others => P.Make (T (I)));
         begin
            Put_Line (A'Length'Image & Live'Image);
         end;
         Check ("others:");
      exception
         when Oops => Check ("others, exception:");
      end;
      begin
         declare
            V : Vs.Vector := [for X of T => P.Make (X)];
         begin
            Put_Line (V.Length'Image & Live'Image);
         end;
         Check ("vector:");
      exception
         when Oops => Check ("vector, exception:");
      end;
   end Test;
begin
   Test ("none", (1, 2, 3));
   Test ("second", (1, 4, 3));
   Test ("third", (1, 2, 4));
end Failures;
