--  Pre'Class and Post'Class of operations of a synchronized interface, which are
--  checked for dispatching calls, and generic units with such a formal type
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Assertions;
procedure Contracts is
   pragma Assertion_Policy (Check);
   package P is
      type Buffer is synchronized interface;
      function Size (B : Buffer) return Natural is abstract;
      procedure Put (B : in out Buffer; N : Integer) is abstract
        with Pre'Class => N > 0, Post'Class => B.Size > 0;
      protected type Cell is new Buffer with
         procedure Put (N : Integer);
         function Size return Natural;
      private
         V : Natural := 0;
      end Cell;
      task type Worker is new Buffer with
         entry Put (N : Integer);
      end Worker;
      function Size (W : Worker) return Natural is (5);
      type Ref is access all Buffer'Class;
   end P;
   package body P is
      protected body Cell is
         procedure Put (N : Integer) is begin V := V + 1; end Put;
         function Size return Natural is (V);
      end Cell;
      task body Worker is
      begin
         loop
            select accept Put (N : Integer) do Put_Line ("worker" & N'Image); end Put;
            or terminate; end select;
         end loop;
      end Worker;
   end P;
   use P;
   generic
      type T is synchronized new Buffer with private;
   procedure Fill (X : in out T);
   procedure Fill (X : in out T) is begin X.Put (7); Put_Line ("size" & X.Size'Image); end Fill;
   procedure Fill_Cell is new Fill (Cell);
   procedure Fill_Worker is new Fill (Worker);
   package Refs is new Ada.Containers.Vectors (Positive, Ref);
   C : aliased Cell;
   W : aliased Worker;
   V : Refs.Vector;
begin
   Fill_Cell (C); Fill_Worker (W);
   V.Append (C'Access); V.Append (W'Access);
   for R of V loop
      R.Put (3); Put_Line (R.Size'Image);
   end loop;
   for R of V loop
      begin
         R.Put (0); Put_Line ("no exception");
      exception when Ada.Assertions.Assertion_Error => Put_Line ("Pre'Class");
      end;
   end loop;
   begin
      C.Put (0); Put_Line ("no exception");
   exception when Ada.Assertions.Assertion_Error => Put_Line ("Pre'Class, direct");
   end;
   begin
      W.Put (0); Put_Line ("no exception");
   exception when Ada.Assertions.Assertion_Error => Put_Line ("Pre'Class, direct entry");
   end;
end Contracts;
