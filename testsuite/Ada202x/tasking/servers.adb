--  Tasks with entries, select statements and a protected type

with Ada.Text_IO; use Ada.Text_IO;
procedure Servers is
   task type Server (Base : Integer) is
      entry Put (X : in Integer);
      entry Get (X : out Integer);
      entry Swap (X : in out Integer; S : in String);
   end Server;
   task body Server is
      V : Integer := Base;
   begin
      loop
         select
            accept Put (X : in Integer) do
               V := X + Base;
            end Put;
         or
            when V > 0 =>
            accept Get (X : out Integer) do
               X := V;
            end Get;
            V := V - 1;
         or
            accept Swap (X : in out Integer; S : in String) do
               declare
                  T : Integer := V;
               begin
                  Put_Line ("swap " & S & Integer'Image (X));
                  V := X;
                  X := T;
               end;
            end Swap;
         or
            terminate;
         end select;
      end loop;
   end Server;
   S : Server (10);
   protected type Counter (Limit : Integer) is
      procedure Add (N : Integer := 1);
      function Value return Integer;
      entry Wait_Full (Last : out Integer);
   private
      Count : Integer := 0;
   end Counter;
   protected body Counter is
      procedure Add (N : Integer := 1) is
      begin
         Count := Count + N;
      end Add;
      function Value return Integer is
      begin
         return Count;
      end Value;
      entry Wait_Full (Last : out Integer) when Count >= Limit is
      begin
         Last := Value;
         Count := 0;
      end Wait_Full;
   end Counter;
   C : Counter (20);
   R : Integer;
begin
   S.Get (R);
   Put_Line (Integer'Image (R));
   S.Put (5);
   S.Get (R);
   Put_Line (Integer'Image (R));
   S.Swap (R, "abc");
   Put_Line (Integer'Image (R));
   declare
      task type Adder;
      task body Adder is
      begin
         for I in 1 .. 5 loop
            C.Add;
            delay 0.01;
         end loop;
         C.Add (N => 1);
      end Adder;
      A : array (1 .. 4) of Adder;
   begin
      C.Wait_Full (R);
      Put_Line ("full" & Integer'Image (R));
   end;
   Put_Line ("left" & Integer'Image (C.Value));
   select
      C.Wait_Full (R);
      Put_Line ("bad");
   else
      Put_Line ("not open");
   end select;
   select
      C.Wait_Full (R);
      Put_Line ("bad");
   or
      delay 0.05;
      Put_Line ("timed out");
   end select;
end Servers;
