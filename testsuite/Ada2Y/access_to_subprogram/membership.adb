with Ada.Text_IO; use Ada.Text_IO;

--  A membership test uses the primitive equality of a limited type, but the
--  predefined one for an array type that is not limited
--  (RM 4.5.2 (28.1/5))

procedure Membership is
   package Lists is
      type Item is limited record
         Key, Mark : Integer := 0;
      end record;

      type Limited_List is array (1 .. 2) of Item;
      function "=" (Left, Right : Limited_List) return Boolean;

      type List is array (1 .. 2) of Integer;
      function "=" (Left, Right : List) return Boolean is (True);
   end Lists;

   package body Lists is
      function "=" (Left, Right : Limited_List) return Boolean is
        (for all I in Left'Range => Left (I).Key = Right (I).Key);
   end Lists;

   use type Lists.Limited_List;

   A, B, C : Lists.Limited_List;
   D : constant Lists.List := (1, 2);
   E : constant Lists.List := (1, 3);
begin
   B (1).Mark := 1;
   C (1).Key := 1;
   Put_Line (Boolean'(A in C | B)'Image & Boolean'(A in C)'Image);
   Put_Line (Boolean'(D in E)'Image & Boolean'(D in E | D)'Image);
end Membership;
