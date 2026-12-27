with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
--  A task is aborted during the initialization of an object
procedure Aborts is
   package P is
      type T is new Ada.Finalization.Limited_Controlled with record N : Integer := 0; end record;
      procedure Initialize (X : in out T);
      procedure Finalize (X : in out T);
      Count : Integer := 0 with Atomic;
   end P;
   package body P is
      procedure Initialize (X : in out T) is begin Count := Count + 1; end;
      procedure Finalize (X : in out T) is begin Count := Count - 1; end;
   end P;
   type R is record A : P.T; B : Integer; C : P.T; end record;
   function Slow return Integer is begin delay 10.0; return 1; end Slow;
   type D is record A : P.T; B : Integer := Slow; C : P.T; end record;
   task W;
   task body W is begin declare X : D; begin Put_Line ("wrong"); end; end W;
begin
   delay 0.3;
   Put_Line ("live" & P.Count'Image);
   abort W;
   delay 0.3;
   Put_Line ("live" & P.Count'Image & W'Terminated'Image);
end Aborts;
