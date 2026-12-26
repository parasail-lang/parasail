--  Tasks with entries, select statements, protected objects and entry
--  families
with Ada.Text_IO; use Ada.Text_IO;
procedure Rendezvous is
   task Server is
      entry Add (X : Integer);
      entry Total (X : out Integer);
      entry Stop;
   end Server;
   task body Server is
      Sum : Integer := 0;
   begin
      loop
         select
            accept Add (X : Integer) do
               Sum := Sum + X;
            end Add;
         or
            accept Total (X : out Integer) do
               X := Sum;
            end Total;
         or
            accept Stop;
            exit;
         end select;
      end loop;
   end Server;

   type Counts is array (1 .. 3) of Natural;
   protected Gate is
      entry Enter (1 .. 3);
      procedure Open (N : Positive);
      function Passed return Counts;
   private
      Next : Natural := 0;
      Done : Counts := (others => 0);
   end Gate;
   protected body Gate is
      entry Enter (for I in 1 .. 3) when Next = I is
      begin
         Done (I) := Done (I) + 1;
         Next := 0;
      end Enter;
      procedure Open (N : Positive) is
      begin
         Next := N;
      end Open;
      function Passed return Counts is (Done);
   end Gate;

   task type Worker (Id : Positive);
   task body Worker is
   begin
      Server.Add (Id * 10);
      Gate.Enter (Id);
   end Worker;

   Result : Integer;
begin
   declare
      A : Worker (1);
      B : Worker (2);
      C : Worker (3);
   begin
      for I in reverse 1 .. 3 loop
         Gate.Open (I);
         while Gate.Passed (I) = 0 loop
            delay 0.001;
         end loop;
      end loop;
   end;
   --  All workers have finished here
   Server.Total (Result);
   Put_Line (Result'Image & Gate.Passed (1)'Image & Gate.Passed (3)'Image);
   select
      Gate.Enter (2);
      Put_Line ("should not get in");
   or
      delay 0.01;
      Put_Line ("closed");
   end select;
   select
      Gate.Enter (1);
   else
      Put_Line ("still closed");
   end select;
   Server.Stop;
   begin
      Server.Add (1);
   exception
      when Tasking_Error => Put_Line ("server has gone");
   end;
end Rendezvous;
