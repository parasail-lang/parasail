package Workers is
   task Adder is
      entry Start (N : Integer);
      entry Result (N : out Integer);
   end Adder;

   task type Worker (Id : Integer);
   One : Worker (1);
   Two : Worker (2);

   task type Echo is
      entry Put (N : Integer);
      entry Get (N : out Integer);
   end Echo;
   type Echo_Array is array (1 .. 3) of Echo;
   Echoes : Echo_Array;
end Workers;
