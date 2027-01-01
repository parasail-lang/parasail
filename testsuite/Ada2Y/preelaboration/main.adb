package Types_0 with Preelaborate is

   type Priv_Yes is private with Preelaborable_Initialization;
   type Priv_No is private;
   type Priv_False is private with Preelaborable_Initialization => False;
   type Priv_Pragma is private;
   pragma Preelaborable_Initialization (Priv_Pragma);

   type Lim is limited private with Preelaborable_Initialization => True;
   type Discr (D : Integer) is private with Preelaborable_Initialization;

   type Root is tagged private with Preelaborable_Initialization;
   type Ext_Yes is new Root with private with Preelaborable_Initialization;
   type Ext_No is new Root with private;

   function Ident (X : Integer) return Integer is (X);

   type Rec_Yes is record
      A : Integer := 3;
      B : Priv_Yes;
      C : String (1 .. 2);
   end record;
   type Rec_Priv is record
      B : Priv_No;
   end record;
   type Rec_Call is record
      A : Integer := Ident (3);
   end record;
   type Rec_Default is record
      B : Rec_Call := (A => 3);
   end record;

   type Rec_Plain is record
      A : Integer := 3;
      C : String (1 .. 2);
   end record;

   type Arr_Yes is array (1 .. 2) of Rec_Yes;
   type Arr_No is array (1 .. 2) of Rec_Call;

   type Int is interface;

   type Derived_Yes is new Rec_Plain;
   type Derived_No is new Rec_Call;

   protected type Prot_Yes with Preelaborable_Initialization is
      function Value return Integer;
   private
      Val : Integer := 7;
   end Prot_Yes;

   protected type Prot_No is
      function Value return Integer;
   private
      Val : Integer := 7;
   end Prot_No;

   protected type Prot_Entry is
      entry Wait;
   end Prot_Entry;

   task type Worker;

   --  A static value can be used for another type
   type Same is private
     with Preelaborable_Initialization =>
       Priv_Yes'Preelaborable_Initialization;

private
   type Priv_Yes is record
      X : Integer := 5;
      P : access Integer;
   end record;
   type Priv_No is null record;
   type Priv_False is null record;
   type Priv_Pragma is new Integer;
   type Lim is limited null record;
   type Discr (D : Integer) is record
      X : Integer := D;
   end record;
   type Root is tagged null record;
   type Ext_Yes is new Root with null record;
   type Ext_No is new Root with null record;
   type Same is new Boolean;
end Types_0;

package body Types_0 is
   protected body Prot_Yes is
      function Value return Integer is (Val);
   end Prot_Yes;
   protected body Prot_No is
      function Value return Integer is (Val);
   end Prot_No;
   protected body Prot_Entry is
      entry Wait when True is
      begin
         null;
      end Wait;
   end Prot_Entry;
   task body Worker is
   begin
      null;
   end Worker;
end Types_0;

generic
   type T1 is private;
   type T2 is private;
   type T3 is private with Preelaborable_Initialization;
package Types_1 with Preelaborate is
   type Pair is private
     with Preelaborable_Initialization =>
       T1'Preelaborable_Initialization and T2'Preelaborable_Initialization;
   function T3_Has return Boolean is (T3'Preelaborable_Initialization);
   Obj : T3;
private
   type Pair is record
      X1 : T1;
      X2 : T2;
   end record;
end Types_1;

with Types_0;
with Types_1;
package Types_2 with Preelaborate is
   package Both is new Types_1
     (Integer, Types_0.Priv_Yes, Types_0.Root);
   package One is new Types_1
     (Types_0.Priv_No, Integer, Integer);
   X : Both.Pair;
end Types_2;

with Types_0; use Types_0;
package Types_3 with Preelaborate is
   O1 : Priv_Yes;
   O2 : Priv_Pragma;
   O3 : Discr (4);
   O4 : Root;
   O5 : Ext_Yes;
   O6 : Arr_Yes;
   O7 : Prot_Yes;
   O8 : Same;
   O9 : Rec_Default;
end Types_3;

with Types_0; use Types_0;
with Types_2; use Types_2;
with Types_3; use Types_3;
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is

   procedure Check (Value, Expected : Boolean; What : String) is
   begin
      if Value /= Expected then
         Put_Line ("Wrong value for " & What);
      end if;
   end Check;

begin
   Check (Priv_Yes'Preelaborable_Initialization, True, "Priv_Yes");
   Check (Priv_No'Preelaborable_Initialization, False, "Priv_No");
   Check (Priv_False'Preelaborable_Initialization, False, "Priv_False");
   Check (Priv_Pragma'Preelaborable_Initialization, True, "Priv_Pragma");
   Check (Lim'Preelaborable_Initialization, True, "Lim");
   Check (Discr'Preelaborable_Initialization, True, "Discr");
   Check (Root'Preelaborable_Initialization, True, "Root");
   Check (Ext_Yes'Preelaborable_Initialization, True, "Ext_Yes");
   Check (Ext_No'Preelaborable_Initialization, False, "Ext_No");
   Check (Rec_Yes'Preelaborable_Initialization, True, "Rec_Yes");
   Check (Rec_Priv'Preelaborable_Initialization, False, "Rec_Priv");
   Check (Rec_Call'Preelaborable_Initialization, False, "Rec_Call");
   Check (Rec_Default'Preelaborable_Initialization, True, "Rec_Default");
   Check (Arr_Yes'Preelaborable_Initialization, True, "Arr_Yes");
   Check (Arr_No'Preelaborable_Initialization, False, "Arr_No");
   Check (Int'Preelaborable_Initialization, True, "Int");
   Check (Derived_Yes'Preelaborable_Initialization, True, "Derived_Yes");
   Check (Derived_No'Preelaborable_Initialization, False, "Derived_No");
   Check (Prot_Yes'Preelaborable_Initialization, True, "Prot_Yes");
   Check (Prot_No'Preelaborable_Initialization, False, "Prot_No");
   Check (Prot_Entry'Preelaborable_Initialization, False, "Prot_Entry");
   Check (Worker'Preelaborable_Initialization, False, "Worker");
   Check (Same'Preelaborable_Initialization, True, "Same");

   Check (Both.Pair'Preelaborable_Initialization, True, "Both.Pair");
   Check (One.Pair'Preelaborable_Initialization, False, "One.Pair");
   Check (Both.T3_Has, True, "T3 in Both");
   Check (One.T3_Has, True, "T3 in One");

   if O7.Value /= 7 then
      Put_Line ("Wrong initial value of a protected object");
   end if;
   if O6 (2).A /= 3 then
      Put_Line ("Wrong initial value of a component");
   end if;

   Put_Line ("Done");
end Main;
