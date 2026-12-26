--  A pipeline of tasks: one produces numbers, some workers find out how
--  many divisors each has, and one collects the results.

with Ada.Text_IO; use Ada.Text_IO;
with Bounded_Buffers;
procedure Pipeline is

   Num_Workers : constant := 4;
   Last_Number : constant := 200;

   type Result is record
      Number, Divisors : Positive := 1;
   end record;

   package Number_Buffers is new Bounded_Buffers (Positive, 5);
   package Result_Buffers is new Bounded_Buffers (Result, 3);

   Numbers : Number_Buffers.Buffer;
   Results : Result_Buffers.Buffer;

   function Num_Divisors (N : Positive) return Positive is
      Count : Natural := 0;
   begin
      for D in 1 .. N loop
         if N mod D = 0 then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Num_Divisors;

   Best : Result;
   Total : Natural := 0;
begin
   declare
      task Collector;

      task body Collector is
         R : Result;
      begin
         loop
            Results.Get (R);
            Total := Total + R.Divisors;
            if R.Divisors > Best.Divisors
              or else (R.Divisors = Best.Divisors and R.Number < Best.Number)
            then
               Best := R;
            end if;
         end loop;
      exception
         when Result_Buffers.End_Of_Data => null;
      end Collector;
   begin
      declare
         task type Worker;

         task body Worker is
            N : Positive;
         begin
            loop
               Numbers.Get (N);
               Results.Put ((N, Num_Divisors (N)));
            end loop;
         exception
            when Number_Buffers.End_Of_Data => null;
         end Worker;

         Workers : array (1 .. Num_Workers) of Worker;
      begin
         for N in 1 .. Last_Number loop
            Numbers.Put (N);
         end loop;
         Numbers.Close;
      end;  --  Wait for the workers
      Results.Close;
   end;  --  Wait for the collector

   Put_Line ("Divisors in all:" & Total'Image);
   Put_Line ("Most divisors:" & Best.Number'Image & " has"
             & Best.Divisors'Image);
end Pipeline;
