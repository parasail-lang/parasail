--  Checks that a value is not null, RM 3.10 (13.1/2), 4.6 (51/4), 6.4.1

with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Null_Exclusions is

   type Func is access function return Integer;
   subtype Some_Func is not null Func;
   type Sure_Func is not null access function return Integer;

   type Ptr is access all Integer;
   subtype Some_Ptr is not null Ptr;

   function One return Integer is (1);
   Object : aliased Integer := 1;

   function No_Func return Func is (null);
   function No_Ptr return Ptr is (null);

   F : Func := No_Func;
   P : Ptr := No_Ptr;
   SF : Some_Func := One'Access;
   SP : Some_Ptr := Object'Access;

   Sure : Sure_Func := One'Access;

   procedure Passed (Name : String) is
   begin
      Put_Line (Name & ": no exception");
   end Passed;

   procedure Raised (Name : String) is
   begin
      Put_Line (Name & ": Constraint_Error");
   end Raised;

   procedure Objects is
   begin
      begin
         SF := F;
         Passed ("assignment");
      exception
         when Constraint_Error => Raised ("assignment");
      end;
      begin
         SP := P;
         Passed ("assignment of a pointer");
      exception
         when Constraint_Error => Raised ("assignment of a pointer");
      end;
      begin
         F := Some_Func (F);
         Passed ("conversion");
      exception
         when Constraint_Error => Raised ("conversion");
      end;
      begin
         P := Some_Ptr'(P);
         Passed ("qualified expression");
      exception
         when Constraint_Error => Raised ("qualified expression");
      end;
      begin
         Sure := Sure_Func (F);
         Passed ("conversion to another type");
      exception
         when Constraint_Error => Raised ("conversion to another type");
      end;
      declare
         procedure Inner is
            X : constant Some_Func := F;
         begin
            Passed ("object" & Integer'Image (X.all));
         end Inner;
      begin
         Inner;
      exception
         when Constraint_Error => Raised ("object");
      end;
      declare
         procedure Inner is
            X : Some_Func;
         begin
            Passed ("object without a value");
         end Inner;
      begin
         Inner;
      exception
         when Constraint_Error => Raised ("object without a value");
      end;
      declare
         X : not null access Integer := Object'Access;
      begin
         X := SP;
         X := P;
         Passed ("object of an anonymous type");
      exception
         when Constraint_Error => Raised ("object of an anonymous type");
      end;
      F := SF;
      Put_Line ("SF is still" & Integer'Image (SF.all + F.all));
      F := null;
   end Objects;

   procedure Parameters is
      procedure By_Mark (X : Some_Func) is null;
      procedure Direct (X : not null Func) is null;
      procedure Anonymous (X : not null access Integer) is null;
      procedure Clear (X : in out Func) is
      begin
         X := null;
      end Clear;
      procedure Set (X : out Ptr) is
      begin
         X := null;
      end Set;
      function Result (X : Func) return Some_Func is (X);
      function Direct_Result return not null Ptr is
      begin
         return P;
      end Direct_Result;
      type R is record
         C : Some_Ptr := Object'Access;
      end record;
      Rec : R;
   begin
      begin
         By_Mark (SF);
         By_Mark (F);
         Passed ("parameter");
      exception
         when Constraint_Error => Raised ("parameter");
      end;
      begin
         Direct (F);
         Passed ("parameter with not null");
      exception
         when Constraint_Error => Raised ("parameter with not null");
      end;
      begin
         Anonymous (Object'Access);
         Anonymous (P);
         Passed ("parameter of an anonymous type");
      exception
         when Constraint_Error => Raised ("parameter of an anonymous type");
      end;
      begin
         Clear (SF);
         Passed ("in out parameter");
      exception
         when Constraint_Error => Raised ("in out parameter");
      end;
      begin
         Set (Rec.C);
         Passed ("out parameter");
      exception
         when Constraint_Error => Raised ("out parameter");
      end;
      Put_Line ("unchanged" & Integer'Image (SF.all + Rec.C.all));
      begin
         F := Result (SF);
         F := Result (null);
         Passed ("result");
      exception
         when Constraint_Error => Raised ("result");
      end;
      begin
         P := Direct_Result;
         Passed ("result with not null");
      exception
         when Constraint_Error => Raised ("result with not null");
      end;
      F := null;
   end Parameters;

   procedure Components is
      type R is record
         C : Some_Func := One'Access;
         D : not null Ptr := Object'Access;
      end record;
      X : R;
      Y : R := (C => <>, others => <>);

      type A is array (Positive range <>) of Some_Ptr;
      V : A := (SP, SP);

      type T (B : Boolean) is record
         case B is
            when True => C : Some_Func;
            when False => null;
         end case;
      end record;
      Without : T (False);
      With_It : T := (True, One'Access);
   begin
      begin
         X.C := F;
         Passed ("component");
      exception
         when Constraint_Error => Raised ("component");
      end;
      begin
         X := (C => SF, D => P);
         Passed ("aggregate");
      exception
         when Constraint_Error => Raised ("aggregate");
      end;
      begin
         V := (1 => SP, 2 => P);
         Passed ("array aggregate");
      exception
         when Constraint_Error => Raised ("array aggregate");
      end;
      begin
         V (2) := P;
         Passed ("array component");
      exception
         when Constraint_Error => Raised ("array component");
      end;
      declare
         procedure Inner is
            Z : T (True);
         begin
            Passed ("default of a variant");
         end Inner;
      begin
         Inner;
      exception
         when Constraint_Error => Raised ("default of a variant");
      end;
      if With_It.B and then not Without.B then
         Put_Line (Integer'Image (X.C.all + Y.C.all + Y.D.all));
      end if;
   end Components;

   package Func_Vectors is new Ada.Containers.Vectors (Positive, Some_Func);
   Vec : Func_Vectors.Vector;

   generic
      type T is private;
   procedure Copy (From : T; To : out T);

   procedure Copy (From : T; To : out T) is
   begin
      To := From;
   end Copy;

   procedure Copy_Func is new Copy (Some_Func);
begin
   Objects;
   Parameters;
   Components;

   Put_Line (Boolean'Image (F in Some_Func) & Boolean'Image (SF in Some_Func)
             & Boolean'Image (P not in Some_Ptr));

   Vec.Append (SF);
   Vec.Append (One'Access);
   begin
      Vec.Append (F);
      Passed ("container");
   exception
      when Constraint_Error => Raised ("container");
   end;
   Put_Line (Vec.Length'Image & Integer'Image (Vec (2).all));

   Copy_Func (SF, SF);
   begin
      Copy_Func (F, SF);
      Passed ("generic");
   exception
      when Constraint_Error => Raised ("generic");
   end;
end Null_Exclusions;
