--  A generic quicksort that sorts the two parts of a large array in tasks of
--  their own.  Compare with examples/qsort.psl.

with Ada.Text_IO; use Ada.Text_IO;
procedure Parallel_Qsort is

   generic
      type Index is range <>;
      type Element is private;
      type Table is array (Index range <>) of Element;
      with function "<" (Left, Right : Element) return Boolean is <>;
      Threshold : Natural := 50;
   procedure Sort (T : in out Table);

   procedure Sort (T : in out Table) is

      procedure Sort_Slice (First, Last : Index'Base) is
         Pivot, Saved : Element;
         I : Index'Base := First;
         J : Index'Base := Last;
      begin
         if First >= Last then
            return;
         end if;
         Pivot := T (First + (Last - First) / 2);
         while I <= J loop
            while T (I) < Pivot loop
               I := I + 1;
            end loop;
            while Pivot < T (J) loop
               J := J - 1;
            end loop;
            if I <= J then
               Saved := T (I);
               T (I) := T (J);
               T (J) := Saved;
               I := I + 1;
               J := J - 1;
            end if;
         end loop;

         if Integer (Last - First) < Threshold then
            Sort_Slice (First, J);
            Sort_Slice (I, Last);
         else
            declare
               task Left_Part;
               task body Left_Part is
               begin
                  Sort_Slice (First, J);
               end Left_Part;
            begin
               Sort_Slice (I, Last);
            end;  --  Waits for the task
         end if;
      end Sort_Slice;
   begin
      Sort_Slice (T'First, T'Last);
   end Sort;

   type Numbers is array (Positive range <>) of Integer;
   procedure Sort_Up is new Sort (Positive, Integer, Numbers);
   procedure Sort_Down is new Sort (Positive, Integer, Numbers, ">");

   type Letters is array (Positive range <>) of Character;
   procedure Sort_Letters is new Sort (Positive, Character, Letters);

   procedure Show (Title : String; N : Numbers) is
   begin
      Put (Title & ":");
      for X of N loop
         Put (X'Image);
      end loop;
      New_Line;
   end Show;

   Few : Numbers := (3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5);
   Many : Numbers (1 .. 1000);
   Seed : Natural := 7;
   Word : Letters := ('p', 'a', 'r', 'a', 's', 'a', 'i', 'l');
begin
   Sort_Up (Few);
   Show ("Up", Few);
   Sort_Down (Few);
   Show ("Down", Few);

   for X of Many loop
      Seed := (Seed * 421 + 1663) mod 7875;
      X := Seed;
   end loop;
   Sort_Up (Many);
   Put_Line
     ("Sorted: "
      & Boolean'Image
        ((for all I in Many'First .. Many'Last - 1 =>
            Many (I) <= Many (I + 1))));
   Show ("First ones", Many (1 .. 6));

   Sort_Letters (Word);
   for C of Word loop
      Put (C);
   end loop;
   New_Line;
end Parallel_Qsort;
