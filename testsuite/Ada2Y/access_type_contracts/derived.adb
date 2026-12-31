with Ada.Text_IO; use Ada.Text_IO;
--  Pre and Post are operational aspects, which a derived type does not
--  inherit, RM 13.1 (15.1/5).  A warning says so.  A subtype has them.
procedure Derived is
   type Act is access procedure (N : Integer) with Pre => N > 0;
   type Child is new Act;                                   --  Warning
   subtype Same is Act;

   procedure Show (N : Integer) is
   begin
      Put_Line ("Show" & N'Image);
   end Show;

   C : constant Child := Show'Access;
   S : constant Same := Show'Access;
begin
   C (0);
   Child (S) (-1);
   Same (C) (1);
   S (0);
exception
   when others => Put_Line ("Same");
end Derived;
