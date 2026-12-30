--  Operations that are nonblocking because of their package, and inherited
--  by types of a package without the aspect (RM 9.5 (29/5))
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited is
   package Fast with Nonblocking is
      type Item is tagged limited private
        with Default_Initial_Condition => Size (Item) = 3;
      function Size (X : Item) return Integer;
      type Small is range 1 .. 10;
      function Twice (X : Small) return Integer is (Integer (X) * 2);
   private
      type Item is tagged limited record
         Value : Integer := 3;
      end record;
      function Size (X : Item) return Integer is (X.Value);
   end Fast;

   package Other is
      type Child is new Fast.Item with record
         More : Integer := 1;
      end record;
      type Grandchild is new Child with null record;
      type Digit is new Fast.Small;
   end Other;

   X : Other.Child;
   Y : Other.Grandchild;
   Z : constant Other.Digit := 4;

   procedure Show with Nonblocking is
   begin
      X.More := Other.Size (X) + Other.Child'Class (Y).Size + Other.Twice (Z);
   end Show;
begin
   Show;
   Put_Line (X.More'Image);
end Inherited;
