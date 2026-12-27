with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  Live is the number of controlled objects that have not been finalized.
--  GNAT forgets to finalize some of the components.
procedure Balance is
   Live : Integer := 0;
   package P is
      type C is new Ada.Finalization.Controlled with record N : Integer := 0; end record;
      overriding procedure Initialize (X : in out C);
      overriding procedure Adjust (X : in out C);
      overriding procedure Finalize (X : in out C);
      function Make (N : Integer) return C;
   end P;
   package body P is
      procedure Initialize (X : in out C) is begin Live := Live + 1; end;
      procedure Adjust (X : in out C) is begin Live := Live + 1; end;
      procedure Finalize (X : in out C) is begin Live := Live - 1; end;
      function Make (N : Integer) return C is
      begin
         return R : C do R.N := N; end return;
      end Make;
   end P;
   type Cs is array (Positive range <>) of P.C;
   type Vec is array (Positive range <>) of Integer;
   T : constant Vec := (3, 1, 4);
   type R is record A : P.C; N : Integer; end record;
   type Rs is array (Positive range <>) of R;
   type Ds is array (Positive range <>) of Cs (1 .. 2);
begin
   declare
      A : Cs := (for I in 1 .. 3 => P.Make (I));
   begin
      Put_Line (Live'Image);
   end;
   Put_Line (Live'Image);
   Live := 0;
   declare
      A : Cs := (1 => P.Make (1), 2 => P.Make (2), 3 => P.Make (3));
   begin
      Put_Line (Live'Image);
   end;
   Put_Line (Live'Image);
   Live := 0;
   declare
      A : Cs := [for X of T => P.Make (X)];
   begin
      Put_Line (Live'Image);
      declare B : constant Cs := [for X of A => X]; begin
      Put_Line (Live'Image); end;
      Put_Line (Live'Image);
      declare B : constant Cs := (for I in 1 .. 3 => A (I)); begin
      Put_Line (Live'Image); end;
      Put_Line (Live'Image);
      A := (for I in 1 .. 3 => P.Make (I));
      Put_Line (Live'Image);
      A := [for X of T => P.Make (X)];
      Put_Line (Live'Image);
   end;
   Put_Line (Live'Image);
   declare
      A : Rs := [for X of T => (P.Make (X), X)];
   begin
      Put_Line (Live'Image & A (2).N'Image & A (3).A.N'Image);
      A := [for X of reverse A => (X with delta N => 4)];
      Put_Line (Live'Image & A (2).N'Image & A (3).A.N'Image);
      A := [for X of reverse A => (X.A, 8)];
      Put_Line (Live'Image & A (2).N'Image & A (3).A.N'Image);
   end;
   Put_Line (Live'Image);
   declare
      A : Ds := [for X of T => (P.Make (X), P.Make (X + 1))];
      B : Ds := [for X of T => [for Y of T when Y < 4 => P.Make (X * Y)]];
   begin
      Put_Line (Live'Image & A (2) (2).N'Image & B (3) (2).N'Image);
   end;
   Put_Line (Live'Image);
end Balance;
