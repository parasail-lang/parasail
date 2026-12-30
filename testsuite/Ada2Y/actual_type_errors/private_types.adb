--  Actual types for formal private types, RM 12.5.1
procedure Private_Types is
   type Rec is record
      C : Integer := 0;
   end record;
   type Tag is tagged record
      C : Integer := 0;
   end record;
   type Abs_Tag is abstract tagged null record;
   type Lim is limited record
      C : Integer := 0;
   end record;
   task type Worker;
   task body Worker is
   begin
      null;
   end Worker;
   type With_Task is record
      W : Worker;
   end record;
   type Row_Of_Tasks is array (1 .. 2) of Worker;
   type Disc (N : Natural) is record
      C : Integer := 0;
   end record;
   type Def_Disc (N : Natural := 0) is record
      C : Integer := 0;
   end record;
   type Two_Disc (N, M : Natural) is null record;
   subtype Small is Natural range 0 .. 10;
   type Small_Disc (N : Small) is null record;
   subtype Disc_5 is Disc (5);

   package P is
      type Unknown (<>) is private;
      type Lim_Priv is limited private;
      type Priv is private;                           --  tagged, in fact
   private
      type Unknown is new Integer;
      type Lim_Priv is new Integer;
      type Priv is tagged null record;
   end P;

   generic
      type T is private;
   package Privates is
   end Privates;
   generic
      type T is limited private;
   package Limiteds is
   end Limiteds;
   generic
      type T (<>) is private;
   package Indefinites is
   end Indefinites;
   generic
      type T is tagged private;
   package Taggeds is
   end Taggeds;
   generic
      type T is abstract tagged limited private;
   package Abstracts is
   end Abstracts;
   generic
      type T (N : Natural) is private;
   package Discriminateds is
   end Discriminateds;
   generic
      type T;
   package Incompletes is
   end Incompletes;
   generic
      type T is tagged;
   package Tagged_Incompletes is
   end Tagged_Incompletes;

   package P1 is new Privates (Rec);                  --  OK
   package P2 is new Privates (Def_Disc);             --  OK
   package P3 is new Privates (Disc_5);               --  OK
   package P4 is new Privates (Disc);                 --  ERROR:
   package P5 is new Privates (String);               --  ERROR:
   package P6 is new Privates (Tag'Class);            --  ERROR:
   package P7 is new Privates (P.Unknown);            --  ERROR:
   package P8 is new Privates (Lim);                  --  ERROR:
   package P9 is new Privates (With_Task);            --  ERROR:
   package P10 is new Privates (Row_Of_Tasks);        --  ERROR:
   package P11 is new Privates (P.Lim_Priv);          --  ERROR:
   package P12 is new Privates (P.Priv);              --  OK
   package P13 is new Privates (Abs_Tag);             --  ERROR:

   package L1 is new Limiteds (Worker);               --  OK
   package L2 is new Limiteds (P.Lim_Priv);           --  OK
   package L3 is new Limiteds (Disc);                 --  ERROR:

   package I1 is new Indefinites (Disc);              --  OK
   package I2 is new Indefinites (Tag'Class);         --  OK
   package I3 is new Indefinites (Lim);               --  ERROR:

   package T1 is new Taggeds (Tag);                   --  OK
   package T2 is new Taggeds (Rec);                   --  ERROR:
   package T3 is new Taggeds (P.Priv);                --  ERROR:
   package T4 is new Taggeds (Abs_Tag);               --  ERROR:

   package A1 is new Abstracts (Abs_Tag);             --  OK
   package A2 is new Abstracts (Worker);              --  ERROR:

   package D1 is new Discriminateds (Disc);           --  OK
   package D2 is new Discriminateds (Rec);            --  ERROR:
   package D3 is new Discriminateds (Two_Disc);       --  ERROR:
   package D4 is new Discriminateds (Small_Disc);     --  ERROR:
   package D5 is new Discriminateds (Disc_5);         --  ERROR:

   package N1 is new Incompletes (Worker);            --  OK
   package N2 is new Incompletes (Disc);              --  OK
   package N3 is new Tagged_Incompletes (Abs_Tag);    --  ERROR:
   package N4 is new Tagged_Incompletes (Tag'Class);  --  OK
   package N5 is new Tagged_Incompletes (Rec);        --  ERROR:

   generic
      type Lim_T is limited private;
      type Unk_T (<>) is private;
      type Priv_T is private;
      type Tag_T is tagged private;
      type Inc_T;
   package Outer is
      package P1 is new Privates (Priv_T);            --  OK
      package P2 is new Privates (Tag_T);             --  OK
      package P3 is new Privates (Lim_T);             --  ERROR:
      package P4 is new Privates (Unk_T);             --  ERROR:
      package T1 is new Taggeds (Tag_T);              --  OK
      package T2 is new Taggeds (Priv_T);             --  ERROR:
      package N1 is new Incompletes (Inc_T);          --  OK
      package N2 is new Limiteds (Inc_T);             --  ERROR:
   end Outer;
begin
   null;
end Private_Types;
