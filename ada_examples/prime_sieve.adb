--  Find prime numbers with a chain of tasks.  Each holds one prime number and
--  passes on the numbers that are not a multiple of it.

with Ada.Text_IO; use Ada.Text_IO;
procedure Prime_Sieve is
   Limit : constant := 60;

   task type Filter;
   type Filter_Access is access Filter;
   function New_Filter return Filter_Access;

   task type Buffer is
      entry Put (N : Natural);
      entry Get (N : out Natural);
   end Buffer;
   type Buffer_Access is access Buffer;

   task body Buffer is
      Item : Natural;
   begin
      loop
         accept Put (N : Natural) do
            Item := N;
         end Put;
         accept Get (N : out Natural) do
            N := Item;
         end Get;
         exit when Item = 0;
      end loop;
   end Buffer;

   protected Next_Input is
      procedure Set (B : Buffer_Access);
      procedure Take (B : out Buffer_Access);
   private
      Input : Buffer_Access;
   end Next_Input;

   protected body Next_Input is
      procedure Set (B : Buffer_Access) is
      begin
         Input := B;
      end Set;

      procedure Take (B : out Buffer_Access) is
      begin
         B := Input;
      end Take;
   end Next_Input;

   protected Primes is
      procedure Add (N : Positive);
      procedure Finish;
      entry Show;
   private
      Found : String (1 .. 200) := (others => ' ');
      Last : Natural := 0;
      Is_Done : Boolean := False;
   end Primes;

   protected body Primes is
      procedure Add (N : Positive) is
         Image : constant String := N'Image;
      begin
         Found (Last + 1 .. Last + Image'Length) := Image;
         Last := Last + Image'Length;
      end Add;

      procedure Finish is
      begin
         Is_Done := True;
      end Finish;

      entry Show when Is_Done is
      begin
         Put_Line ("Primes:" & Found (1 .. Last));
      end Show;
   end Primes;

   function New_Filter return Filter_Access is (new Filter);

   task body Filter is
      Input, Output : Buffer_Access;
      Prime, N : Natural;
      Next : Filter_Access;
   begin
      Next_Input.Take (Input);
      Input.Get (Prime);
      if Prime = 0 then
         Primes.Finish;
      else
         Primes.Add (Prime);
         Output := new Buffer;
         Next_Input.Set (Output);
         Next := New_Filter;
         loop
            Input.Get (N);
            if N = 0 or else N mod Prime /= 0 then
               Output.Put (N);
            end if;
            exit when N = 0;
         end loop;
      end if;
   end Filter;

   Source : constant Buffer_Access := new Buffer;
   First : Filter_Access;
begin
   Next_Input.Set (Source);
   First := New_Filter;
   for N in 2 .. Limit loop
      Source.Put (N);
   end loop;
   Source.Put (0);
   Primes.Show;
end Prime_Sieve;
