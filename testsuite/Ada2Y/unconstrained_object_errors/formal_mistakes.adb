--  Mistakes with the aspect Constrained of formal parameters and objects
procedure Formal_Mistakes is
   subtype Free is String with Constrained => False;
   subtype Three is String (1 .. 3);

   procedure Grow (S : in out String with Constrained => False) is null;
   procedure Grow_Free (N : Integer; S : in out Free) is null;
   procedure Keep (S : in out String with Constrained => True) is null;
   procedure Bad_1
     (S : String with Constrained => False) is null;         --  ERROR: "in"
   procedure Bad_2
     (I : out Integer with Constrained => True) is null;     --  ERROR
   procedure Bad_3
     (S : out Three with Constrained => False) is null;      --  ERROR

   generic
      X : in out String with Constrained => False;
   package Flexible is end Flexible;

   generic
      X : in out String with Constrained => True;
   package Fixed is end Fixed;

   type Pair is record
      A : String;
      B : Three;
   end record;

   type Root is tagged record
      Name : String;
   end record;
   procedure Rename (R : in out Root; To : in out Free) is null;

   F : String := "a" with Constrained => False;
   K : String := "a";
   P : Pair;
   R : Root;

   package F1 is new Flexible (F);
   package F2 is new Flexible (K);                           --  ERROR
   package F3 is new Flexible (P.A);
   package F4 is new Fixed (K);
   package F5 is new Fixed (F);                              --  ERROR
   package F6 is new Fixed (P.B);

   procedure Unknown (S : in out String) is
   begin
      Grow (S);               --  This depends on the actual parameter
      Keep (S);
   end Unknown;
begin
   Grow (F);
   Grow (K);                                                 --  ERROR
   Grow (F (1 .. 1));                                        --  ERROR
   Grow (P.A);
   Grow (P.B);                                               --  ERROR
   Grow_Free (S => F, N => 1);
   Grow_Free (S => K, N => 1);                               --  ERROR
   Keep (F);
   Keep (K);
   R.Rename (F);
   R.Rename (K);                                             --  ERROR
   Rename (R, K);                                            --  ERROR
end Formal_Mistakes;
