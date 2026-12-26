--  Package Ada.Tags

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Tags; use Ada.Tags;
procedure Tags is
   package P is
      type I is interface;
      type T is tagged record
         X : Integer := 1;
      end record;
      type D is new T and I with record
         Y : Integer := 2;
      end record;
      type E is new D with null record;
      type A is abstract tagged null record;
   end P;
   use P;
   procedure Show (X : T'Class) is
   begin
      Put_Line (Expanded_Name (X'Tag) & " " & Boolean'Image (X'Tag = D'Tag));
      if X'Tag /= T'Tag then
         Put_Line ("parent " & Expanded_Name (Parent_Tag (X'Tag)));
      end if;
   end Show;
   type Acc is access all T'Class;
   VT : aliased T;
   VD : aliased D;
   VE : E;
   R : Acc := VD'Access;
   G : Tag := No_Tag;
begin
   Show (VT);
   Show (VD);
   Show (VE);
   Show (R.all);
   Put_Line (Boolean'Image (R.all'Tag = D'Tag));
   Put_Line (Boolean'Image (T'Class (VD)'Tag = D'Tag));
   Put_Line (Boolean'Image (T'Class'Tag = T'Tag));
   Put_Line (Boolean'Image (G = No_Tag));
   Put_Line (Boolean'Image (Is_Descendant_At_Same_Level (E'Tag, T'Tag)));
   Put_Line (Boolean'Image (Is_Descendant_At_Same_Level (T'Tag, E'Tag)));
   Put_Line (Boolean'Image (Internal_Tag (External_Tag (D'Tag)) = D'Tag));
   Put_Line (Natural'Image (Interface_Ancestor_Tags (E'Tag)'Length));
   begin
      G := Internal_Tag ("nonsense");
      Put_Line ("no exception");
   exception
      when Tag_Error => Put_Line ("tag error");
   end;
   begin
      Put_Line (Expanded_Name (G));
   exception
      when Tag_Error => Put_Line ("tag error");
   end;
end Tags;
