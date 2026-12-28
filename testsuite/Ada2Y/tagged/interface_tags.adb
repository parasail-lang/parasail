--  The tag of an object that is seen as one of an interface type, whose
--  operations have other positions than those of the object's type

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Tags;
procedure Interface_Tags is
   package P is
      type H is tagged record X : Integer := 1; end record;
      function First (V : H) return Integer is (V.X);
      type Named is interface;
      function Name (V : Named) return Integer is abstract;
      type E is new H and Named with record Y : Integer := 2; end record;
      function Name (V : E) return Integer is (V.Y);
   end P;
   use P;
   X : E;
   N : constant Named'Class := X;
   procedure Show (V : Named'Class) is
   begin
      Put_Line (Ada.Tags.Expanded_Name (V'Tag) & Name (V)'Image);
   end Show;
begin
   Put_Line (Ada.Tags.Expanded_Name (N'Tag) & Name (N)'Image);
   Show (X);
   Show (N);
end Interface_Tags;
