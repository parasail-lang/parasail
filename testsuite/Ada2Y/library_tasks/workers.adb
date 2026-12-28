with Shared;
package body Workers is
   Offset : Integer := 1000;

   task body Adder is
      Sum : Integer := 0;
   begin
      loop
         select
            accept Start (N : Integer) do
               Sum := Sum + N;
            end Start;
         or
            accept Result (N : out Integer) do
               N := Sum + Offset;
            end Result;
         or
            terminate;
         end select;
      end loop;
   end Adder;

   task body Worker is
   begin
      for I in 1 .. 10 loop
         Shared.Counter.Add (Id);
      end loop;
   end Worker;

   task body Echo is
      Last : Integer := 0;
   begin
      loop
         select
            accept Put (N : Integer) do
               Last := N;
            end Put;
         or
            accept Get (N : out Integer) do
               N := Last;
            end Get;
         or
            terminate;
         end select;
      end loop;
   end Echo;
end Workers;
