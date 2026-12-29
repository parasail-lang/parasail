--  The tags of interfaces and abstract types that are derived from others
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Tags;
procedure Tags is
   package P is
   type Root is abstract tagged null record;
   procedure Op (X : Root) is abstract;
   type Mid is abstract new Root with null record;
   type LRec is new Mid with record V : Integer := 4; end record;
   procedure Op (X : LRec) is null;
   type I1 is interface;
   procedure Q (X : I1) is abstract;
   type I2 is interface;
   type No_Child is abstract tagged null record;
   function Make return No_Child is abstract;
   function Create return No_Child renames Make;  --  need not be abstract
   type L2 is new I1 with null record;
   procedure Q (X : L2) is null;
   end P;
   use P;
   procedure Show (X : Root'Class) is begin Put_Line (Ada.Tags.Expanded_Name (X'Tag)); end Show;
   procedure Show2 (X : Mid'Class) is begin Put_Line (Ada.Tags.Expanded_Name (X'Tag)); end Show2;
   procedure Show3 (X : I1'Class) is begin Put_Line (Ada.Tags.Expanded_Name (X'Tag)); end Show3;
   X : LRec; Y : L2;
begin
   Show (X); Show2 (X); Show3 (Y);
   Put_Line (Ada.Tags.Expanded_Name (Mid'Tag));
   Put_Line (Ada.Tags.Expanded_Name (I2'Tag));
end Tags;
