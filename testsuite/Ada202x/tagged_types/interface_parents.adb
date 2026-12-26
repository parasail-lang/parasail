with Ada.Text_IO; use Ada.Text_IO;
procedure Interface_Parents is
   package P is
      type Sized is interface;
      function Size (S : Sized) return Integer is abstract;
      type Growing is interface and Sized;
      procedure Grow (G : in out Growing; By : Integer) is abstract;
      type Box is new Growing with record N : Integer := 10; end record;
      overriding function Size (S : Box) return Integer is (S.N);
      overriding procedure Grow (G : in out Box; By : Integer);
   end P;
   package body P is
      overriding procedure Grow (G : in out Box; By : Integer) is
      begin G.N := G.N + By;
      end Grow;
   end P;
   use P;
   B : Box;
   procedure S1 (S : Sized'Class) is
   begin Put_Line (Integer'Image (S.Size));
   end S1;
   procedure S2 (S : in out Growing'Class) is
   begin S.Grow (2);
      Put_Line (Integer'Image (S.Size));
      S1 (S);
      S1 (Sized'Class (S));
   end S2;
begin
   S1 (B); S2 (B);
end Interface_Parents;
