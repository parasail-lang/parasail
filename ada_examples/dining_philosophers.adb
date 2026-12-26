--  Five philosophers share five forks.  Each takes both forks at once from a
--  protected object, so that they cannot wait for one another forever.
--  Compare with examples/dining_phils.psl.

with Ada.Text_IO; use Ada.Text_IO;
procedure Dining_Philosophers is

   type Seat is mod 5;
   type Name is (Aristotle, Kant, Spinoza, Marx, Russell);
   Meals_Wanted : constant := 20;

   type Fork_Set is array (Seat) of Boolean;
   type Meal_Counts is array (Seat) of Natural;

   protected Table is
      entry Pick_Up (Seat);  --  One for each philosopher
      procedure Put_Down (S : Seat);
      function Meals return Meal_Counts;
      function Most_Eating return Natural;
   private
      Is_Free : Fork_Set := (others => True);
      Eaten : Meal_Counts := (others => 0);
      Eating, Max_Eating : Natural := 0;
   end Table;

   protected body Table is
      entry Pick_Up (for S in Seat) when Is_Free (S) and Is_Free (S + 1) is
      begin
         Is_Free (S) := False;
         Is_Free (S + 1) := False;
         Eating := Eating + 1;
         Max_Eating := Integer'Max (Max_Eating, Eating);
      end Pick_Up;

      procedure Put_Down (S : Seat) is
      begin
         Is_Free (S) := True;
         Is_Free (S + 1) := True;
         Eating := Eating - 1;
         Eaten (S) := Eaten (S) + 1;
      end Put_Down;

      function Meals return Meal_Counts is (Eaten);
      function Most_Eating return Natural is (Max_Eating);
   end Table;
begin
   declare
      task type Philosopher is
         entry Sit_Down (S : Seat);
      end Philosopher;

      task body Philosopher is
         My_Seat : Seat;
      begin
         accept Sit_Down (S : Seat) do
            My_Seat := S;
         end Sit_Down;
         for Meal in 1 .. Meals_Wanted loop
            Table.Pick_Up (My_Seat);
            delay 0.0;  --  Eat
            Table.Put_Down (My_Seat);
         end loop;
      end Philosopher;

      Philosophers : array (Seat) of Philosopher;
   begin
      for S in Seat loop
         Philosophers (S).Sit_Down (S);
      end loop;
   end;  --  Waits until all are done

   for S in Seat loop
      Put_Line
        (Name'Image (Name'Val (Seat'Pos (S))) & " ate"
         & Natural'Image (Table.Meals (S)) & " times");
   end loop;
   Put_Line
     ("Never more than two at once: "
      & Boolean'Image (Table.Most_Eating <= 2));
end Dining_Philosophers;
