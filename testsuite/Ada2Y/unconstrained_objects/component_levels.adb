with Ada.Text_IO; use Ada.Text_IO;
--  The component accessibility checks for class-wide components, RM 3.3.1 (13),
--  4.3.1 (20), 4.3.3 (23.1)
procedure Component_Levels is
   package Events is
      type Event is tagged record
         Code : Natural := 0;
      end record;
      type Alarm is new Event with record
         Level : Positive := 1;
      end record;
      type Event_Ptr is access all Event'Class;
      Base : aliased Event;
      Current : Event_Ptr := Base'Access;

      type Rec is record
         A : Integer := 1;
         E : Event'Class := Current.all;
         B : Integer := 2;
      end record;
      type One is record
         E : Event'Class := Current.all;
      end record;
      type Parent is tagged record
         E : Event'Class := Current.all;
      end record;
      type Root is tagged null record;
      type Extension is new Root with record
         E : Event'Class := Current.all;
      end record;
      type Variants (Has_Event : Boolean := True) is record
         case Has_Event is
            when True => E : Event'Class := Current.all;
            when False => null;
         end case;
      end record;
      type Arr is array (Positive range <>) of Event'Class;
      type Matrix is array (1 .. 2, 1 .. 2) of Event'Class;
   end Events;
   use Events;

   generic
      type T is private;
      with function Make return T;
      Name : String;
   procedure Check;
   procedure Check is
   begin
      declare
         X : constant T := Make;
      begin
         Put_Line (Name & ": no exception");
      end;
   exception
      when Program_Error => Put_Line (Name & ": Program_Error");
   end Check;

   procedure Check_All (Title : String; E : Event'Class) is
      type Inner is record
         C : Event'Class := E;
      end record;
      type Inner_Parent is new Parent with record
         N : Integer := 1;
      end record;

      function Make_Rec return Rec is (A => 1, E => E, B => 2);
      function Make_One return One is (E => E);
      function Make_Ext return Extension is (E => E);
      function Make_Ext_2 return Extension is (Root with E => E);
      function Make_Variants return Variants is (True, E);
      function Make_Inner return Inner is (C => E);
      function Make_Child return Inner_Parent is (E => E, N => 2);
      function Default_Rec return Rec is (1, others => <>);
      procedure Check_Rec is new Check (Rec, Make_Rec, "record");
      procedure Check_One is new Check (One, Make_One, "one component");
      procedure Check_Ext is new Check (Extension, Make_Ext, "extension");
      procedure Check_Ext_2 is new Check (Extension, Make_Ext_2, "ancestor");
      procedure Check_Variants is new Check
        (Variants, Make_Variants, "variant");
      procedure Check_Inner is new Check (Inner, Make_Inner, "inner type");
      procedure Check_Child is new Check
        (Inner_Parent, Make_Child, "inherited component");
      procedure Check_Default is new Check (Rec, Default_Rec, "box");
   begin
      Put_Line (Title);
      Check_Rec;
      Check_One;
      Check_Ext;
      Check_Ext_2;
      Check_Variants;
      Check_Inner;
      Check_Child;
      Check_Default;
      begin
         declare
            X : One;
         begin
            Put_Line ("default:" & X.E.Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("default: Program_Error");
      end;
      begin
         declare
            X : Variants;
         begin
            Put_Line ("default variant:" & X.E.Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("default variant: Program_Error");
      end;
      begin
         declare
            X : constant Arr := (Base, E);
         begin
            Put_Line ("array:" & X (2).Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("array: Program_Error");
      end;
      begin
         declare
            X : constant Arr := (1 .. 2 => Base, 3 => E, 4 .. 5 => Base);
         begin
            Put_Line ("named array:" & X (3).Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("named array: Program_Error");
      end;
      begin
         declare
            X : constant Arr := [for I in 1 .. 3 => E];
         begin
            Put_Line ("iterated:" & X (3).Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("iterated: Program_Error");
      end;
      begin
         declare
            X : constant Matrix := ((Base, Base), (Base, E));
         begin
            Put_Line ("matrix:" & X (2, 2).Code'Image);
         end;
      exception
         when Program_Error => Put_Line ("matrix: Program_Error");
      end;
   end Check_All;

   procedure Deeper is
      type Local is new Event with null record;
      L : aliased Local := (Code => 9);
   begin
      Current := L'Unchecked_Access;
      Check_All ("local event", L);
      Current := Base'Access;
   end Deeper;
begin
   Check_All ("alarm", Alarm'(Code => 3, Level => 4));
   Deeper;
end Component_Levels;
