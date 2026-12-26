with Ada.Text_IO; use Ada.Text_IO;
procedure Interface_Calls is
   package P is
      type Sized is interface;
      function Size (S : Sized) return Integer is abstract;
      type Growing is interface and Sized;
      procedure Grow (G : in out Growing; By : Integer) is abstract;
      type Root is abstract tagged record Id : Integer := 1; end record;
      function Name (R : Root) return String is abstract;
      type Box is new Root and Growing with record N : Integer := 10;
      end record;
      overriding function Name (R : Box) return String
        is ("box" & Integer'Image (R.Id));
      overriding function Size (S : Box) return Integer is (S.N);
      overriding procedure Grow (G : in out Box; By : Integer);
      type Big_Box is new Box with record M : Integer := 100; end record;
      overriding function Size (S : Big_Box) return Integer is (S.N + S.M);
      type Rock is new Root with null record;
      overriding function Name (R : Rock) return String is ("rock");
      type Root_Ptr is access Root'Class;
   end P;
   package body P is
      overriding procedure Grow (G : in out Box; By : Integer) is
      begin G.N := G.N + By;
      end Grow;
   end P;
   use P;
   procedure Feed (R : in out Root'Class) is
   begin
      Put (R.Name & ":");
      if R in Growing'Class then
         Growing'Class (R).Grow (5);
         Put (" grown to" & Integer'Image (Sized'Class (R).Size));
      end if;
      if R in Sized'Class then
         declare S : Sized'Class renames Sized'Class (R); begin
            Put (" size" & Integer'Image (Size (S)));
            if S in Root'Class then Put (" back to " & Root'Class (S).Name);
            end if;
         end;
      else
         Put (" no size");
      end if;
      New_Line;
   end Feed;
   A : array (1 .. 3) of Root_Ptr := (new Box, new Rock, new Big_Box);
begin
   for P of A loop Feed (P.all); end loop;
   for P of A loop Feed (P.all); end loop;
   begin
      Put_Line (Integer'Image (Sized'Class (A (2).all).Size));
   exception when Constraint_Error => Put_Line ("Constraint_Error");
   end;
end Interface_Calls;
