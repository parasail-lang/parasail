with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
with Ada.Iterator_Interfaces;
--  As in Aliased_Operands, for iterators and conditional expressions.  GNAT
--  finalizes the objects at once.
procedure Aliased_Iterators is
   type T is new Ada.Finalization.Limited_Controlled with record
      N : aliased Integer := 0;
   end record;
   overriding procedure Finalize (X : in out T);
   overriding procedure Finalize (X : in out T) is
   begin
      if X.N /= 0 then Put_Line ("  finalize" & X.N'Image); end if;
      X.N := -1;
   end Finalize;
   function F (N : Integer) return T is
   begin
      return X : T do X.N := N; end return;
   end F;
   function Has (C : Integer) return Boolean is (C > 0);
   package Iters is new Ada.Iterator_Interfaces (Integer, Has);
   type Walker (Over : not null access constant Integer) is
     limited new Iters.Forward_Iterator with null record;
   overriding function First (W : Walker) return Integer is (W.Over.all);
   overriding function Next (W : Walker; C : Integer) return Integer is (if W.Over.all < 0 then -99 else C - 1);
   function Walk (L : aliased T) return Walker is ((Over => L.N'Access));
   function Plain (L : T; M : aliased T) return Walker is ((Over => M.N'Access));
   function Twice (W : aliased Walker) return Walker is ((Over => W.Over));
begin
   for C in Walk (F (2)) loop
      Put_Line ("loop" & C'Image);
   end loop;
   Put_Line ("after the loop");
   for C in Plain (F (8), F (2)) loop
      Put_Line ("loop" & C'Image);
   end loop;
   Put_Line ("after the loop");
   declare
      R : Walker renames Walk ((if Plain (F (7), F (6)).Over.all = 6 then F (4) else F (5)));
   begin
      Put_Line ("in the block" & R.Over.all'Image);
   end;
   Put_Line ("after the block");
   declare
      Four : Boolean := Ada.Text_IO.Is_Open (Standard_Output);
      R : Walker renames Walk ((if Four then F (4) else F (5)));
   begin
      Put_Line ("in the block" & R.Over.all'Image);
   end;
   declare
      R : Walker renames
        Walk ((declare Q : constant Integer := 4; begin F (Q)));
   begin
      Put_Line ("in the block" & R.Over.all'Image);
   end;
   Put_Line (Walk ((if F (1).N = 1 then F (4) else F (5))).Over.all'Image);
   Put_Line (Walk ((case F (1).N is when 1 => F (4), when others => F (5)))
     .Over.all'Image);
   --  The same for the initial value of an object
   declare
      X : Walker := Walk (F (2));
   begin
      Put_Line ("object" & X.Over.all'Image);
   end;
   declare
      package P is
         X : constant Walker := Plain (F (5), F (6));
      end P;
   begin
      Put_Line ("in a package" & P.X.Over.all'Image);
   end;
   declare
      X : constant Integer := Walk (F (4)).Over.all;
   begin
      Put_Line ("value" & X'Image);
   end;
end Aliased_Iterators;
