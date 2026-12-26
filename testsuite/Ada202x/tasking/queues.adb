--  Entry families, requeue, abort and asynchronous select

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;
procedure Queues is
   type Idx is range 1 .. 3;
   task T is
      entry Start;
      entry Fam (Idx) (X : in out Integer);
      entry Boom;
      entry Stop;
   end T;
   task body T is
   begin
      accept Start;
      for I in reverse Idx loop
         accept Fam (I) (X : in out Integer) do
            X := X * Integer (I);
         end Fam;
      end loop;
      begin
         accept Boom do
            raise Constraint_Error with "boom";
         end Boom;
      exception
         when Constraint_Error => null;  --  The order of the messages would vary
      end;
      accept Stop do
         Put_Line ("stopping");
      end Stop;
   end T;
   V : Integer := 1;
   protected P is
      entry E (Boolean) (N : Integer);
      procedure Set (B : Boolean);
      entry Q (N : Integer);
   private
      Open : Boolean := False;
   end P;
   protected body P is
      entry E (for B in Boolean) (N : Integer) when Open = B is
      begin
         Put_Line ("E " & Boolean'Image (B) & Integer'Image (N) & Integer'Image (E (B)'Count));
      end E;
      procedure Set (B : Boolean) is
      begin
         Open := B;
      end Set;
      entry Q (N : Integer) when True is
      begin
         requeue E (True) with abort;
      end Q;
   end P;
begin
   T.Start;
   T.Fam (3) (V);
   V := (V + 1) mod 1000;
   T.Fam (2) (V);
   T.Fam (1) (V);
   Put_Line (Integer'Image (V));
   begin
      T.Boom;
   exception
      when E : Constraint_Error => Put_Line ("main: " & Exception_Message (E));
   end;
   Put_Line (Boolean'Image (T'Callable) & Boolean'Image (T'Terminated));
   T.Stop;
   delay 0.05;
   Put_Line (Boolean'Image (T'Callable) & Boolean'Image (T'Terminated));
   begin
      T.Start;
   exception
      when Tasking_Error => Put_Line ("tasking error");
   end;
   P.E (False) (7);
   declare
      task A;
      task body A is
      begin
         P.Q (9);
         Put_Line ("A done");
      end A;
   begin
      delay 0.05;
      P.Set (True);
   end;
   declare
      task type W (N : Integer);
      type Ptr is access W;
      Q : Ptr;
      task body W is
      begin
         loop
            delay 0.01;
         end loop;
      exception
         when others => Put_Line ("not seen");
      end W;
   begin
      Q := new W (3);
      delay 0.03;
      abort Q.all;
      while not Q'Terminated loop delay 0.01; end loop;
      Put_Line ("aborted" & Integer'Image (Q.N));
   end;
   select
      delay 0.05;
      Put_Line ("triggered");
   then abort
      loop
         V := (V + 1) mod 1000;
         delay 0.0;
      end loop;
   end select;
   select
      P.E (True) (11);
      Put_Line ("immediate");
   then abort
      Put_Line ("no");
   end select;
   select
      P.E (False) (11);
      Put_Line ("no");
   then abort
      Put_Line ("abortable done");
   end select;
end Queues;
