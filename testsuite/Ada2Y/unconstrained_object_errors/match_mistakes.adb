--  The aspect Constrained belongs to the nominal subtype, so it is compared
--  where subtypes have to match statically (RM 4.9.1 (2/5))
procedure Match_Mistakes is
   subtype Flexible is String with Constrained => False;
   subtype Pinned is String with Constrained => True;

   procedure P1 (X : in out String with Constrained => False);
   procedure P1 (X : in out String) is null;                 --  ERROR:

   procedure P2 (X : in out String with Constrained => False);
   procedure P2 (X : in out String with Constrained => False) is null;

   procedure P3 (X : in out String with Constrained => False);
   procedure P3 (X : in out Flexible) is null;

   procedure P4 (X : in out String);
   procedure P4 (X : in out Pinned) is null;                 --  ERROR:

   procedure P5 (X : in Flexible);
   procedure P5 (X : in String) is null;                     --  ERROR:

   type Plain_Proc is access procedure (X : in out String);
   type Flexible_Proc is access procedure
     (X : in out String with Constrained => False);
   Q1 : Plain_Proc := P2'Access;                             --  ERROR:
   Q2 : Flexible_Proc := P2'Access;
   Q3 : Flexible_Proc := P3'Access;

   package Types is
      type Root is tagged null record;
      procedure Set (X : in out Root; S : in out String);
      procedure Get (X : in out Root;
                     S : in out String with Constrained => False);
      type Child is new Root with null record;
      overriding procedure Set                               --  ERROR:
        (X : in out Child;
         S : in out String with Constrained => False);
      overriding procedure Get
        (X : in out Child;
         S : in out String with Constrained => False);
   end Types;
   package body Types is
      procedure Set (X : in out Root; S : in out String) is null;
      procedure Get (X : in out Root;
                     S : in out String with Constrained => False) is null;
      overriding procedure Set
        (X : in out Child;
         S : in out String with Constrained => False) is null;
      overriding procedure Get
        (X : in out Child;
         S : in out String with Constrained => False) is null;
   end Types;

   --  The body of a generic unit relies on this

   generic
      type Vector is array (Positive range <>) of Character;
   package Old is
   end Old;

   package I1 is new Old (String);
   package I2 is new Old (Flexible);                         --  ERROR:
   package I3 is new Old (Pinned);
begin
   null;
end Match_Mistakes;
