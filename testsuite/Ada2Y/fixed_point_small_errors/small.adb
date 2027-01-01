procedure Small is
   --  Rules for the delta and the small, RM 3.5.9 (5, 6), 3.5.10 (2)
   Half : constant := 0.5;
   Var  : Long_Float := 0.1;

   type Large_1 is delta 0.5 range 0.0 .. 10.0
     with Small => 0.6;                                     --  ERROR
   type Large_2 is delta 0.5 range 0.0 .. 10.0;
   for Large_2'Small use Half + 0.001;                      --  ERROR
   type Zero is delta 0.5 range 0.0 .. 10.0
     with Small => 0.0;                                     --  ERROR
   type Negative is delta 0.5 range 0.0 .. 10.0;
   for Negative'Small use -Half;                            --  ERROR
   type Not_Static is delta 0.5 range 0.0 .. 10.0
     with Small => Var;                                     --  ERROR
   type Not_Real is delta 2.0 range 0.0 .. 10.0
     with Small => 1;                                       --  ERROR
   type Delta_Zero is delta 0.0 range 0.0 .. 10.0;          --  ERROR
   type Delta_Var is delta Var range 0.0 .. 10.0;           --  ERROR
   type Delta_Dec is delta 0.02 digits 6;                   --  ERROR
begin
   null;
end Small;
