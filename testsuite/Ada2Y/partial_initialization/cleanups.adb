--  Exceptions raised by Finalize while an initialization is abandoned or a
--  value is computed, results of functions that do not return, and objects
--  whose components change
pragma Assertion_Policy (Check);with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Cleanups is
   Oops : exception;
   package Parts is
      Bad_Make, Bad_Final : Integer := 0;
      type Part is new Ada.Finalization.Controlled with record
         N : Natural := 0;
      end record;
      overriding procedure Adjust (P : in out Part);
      overriding procedure Finalize (P : in out Part);
      function Make (N : Natural) return Part;
      function Val (P : Part) return Integer is (P.N);
      Live : Integer := 0;
      type Variant (Big : Boolean := False) is record
         A : Part;
         case Big is
            when True  => B, C : Part;
            when False => null;
         end case;
      end record;
      type Three is record
         A, B, C : Part;
      end record;
   end Parts;
   package body Parts is
      procedure Adjust (P : in out Part) is
      begin
         if P.N > 0 then
            Live := Live + 1;
         end if;
      end Adjust;
      procedure Finalize (P : in out Part) is
      begin
         if P.N > 0 then
            Live := Live - 1;
            if P.N = Bad_Final then
               raise Constraint_Error;
            end if;
         end if;
      end Finalize;
      function Make (N : Natural) return Part is
      begin
         if N = Bad_Make then
            raise Oops;
         end if;
         Live := Live + 1;
         return (Ada.Finalization.Controlled with N => N);
      end Make;
   end Parts;
   use Parts;

   procedure Show (What : String) is
   begin
      Put_Line (What & ", live:" & Live'Image);
      Live := 0;
      Bad_Make := 0;
      Bad_Final := 0;
   end Show;

   function Next (P : Part) return Part is (Make (P.N + 1));

   function Extended (Fails : Boolean) return Three is
   begin
      return R : Three do
         R.A := Make (1);
         R.B := Make (2);
         if Fails then
            raise Oops;
         end if;
         R.C := Make (3);
      end return;
   end Extended;

   function Handled (Fails : Boolean) return Three is
   begin
      return R : Three do
         R.A := Make (1);
         if Fails then
            raise Oops;
         end if;
      end return;
   exception
      when Oops =>
         return (Make (4), Make (5), Make (6));
   end Handled;

   function Checked (P : Part) return Part
     with Post => Val (Checked'Result) < 5;
   function Checked (P : Part) return Part is
   begin
      return P;
   end Checked;

   function With_Local return Part is
      Local : Part := Make (8);
   begin
      return Make (9);
   end With_Local;
begin
   begin   --  the cleanup goes on, and then Program_Error is raised (RM 7.6.1 (19))
      Bad_Make := 3;
      Bad_Final := 2;
      declare
         X : Three := (Make (1), Make (2), Make (3));
      begin
         Put_Line ("wrong");
      end;
   exception
      when Program_Error => Show ("oops in the initial value");
   end;

   begin   --  the temporary fails after X is complete
      Bad_Final := 1;
      declare
         X : Part := Next (Make (1));
      begin
         Put_Line ("wrong");
      end;
   exception
      when Program_Error => Show ("temporary of a declaration");
   end;

   begin
      Bad_Final := 8;
      declare
         X : Part := With_Local;
      begin
         Put_Line ("wrong");
      end;
   exception
      when Program_Error => Show ("local object of a function");
   end;

   declare
      X : Three := Extended (Fails => False);
   begin
      X := Extended (Fails => True);
      Put_Line ("wrong");
   exception
      when Oops => Put_Line (Val (X.C)'Image & Live'Image);
   end;
   Show ("extended return");

   declare
      X : Three := Handled (Fails => False);
      Y : Three := Handled (Fails => True);
   begin
      Put_Line (Val (X.A)'Image & Val (Y.C)'Image & Live'Image);
   end;
   Show ("handler in the function");

   begin
      declare
         X : Part := Checked (Make (4));
         Y : Part := Checked (Make (5));
      begin
         Put_Line ("wrong");
      end;
   exception
      when others => Show ("postcondition");
   end;

   declare
      Small : Variant := (Big => False, A => Make (1));
      Large : constant Variant := (True, Make (2), Make (3), Make (4));
      X : Variant := Small;
   begin
      Put (Live'Image);
      X := Large;
      Put (Live'Image);
      X := Small;
      Put (Live'Image);
      X := (True, Make (5), Make (6), Make (7));
      Put (Live'Image);
      Bad_Make := 6;
      X := (True, Make (5), Make (6), Make (7));
      Put_Line ("wrong");
   exception
      when Oops => Put_Line (Live'Image);
   end;
   Show ("variants");

   declare   --  the new value of X is finalized if finalizing the old one fails
      X : Part := Make (1);
   begin
      Bad_Final := 1;
      X := Make (2);
      Put_Line ("wrong");
   exception
      when Program_Error =>
         Bad_Final := 0;
         Put_Line (Val (X)'Image & Live'Image);
         Live := Live + 1;   --  X is finalized again
   end;
   Show ("target of an assignment");

   declare
      task type Worker (N : Integer);
      task body Worker is
         X : Three := (Make (1), Make (2), Make (N));
      begin
         null;
      end Worker;
   begin
      Bad_Make := 3;
      declare
         W : Worker (3);
      begin
         null;
      end;
   exception
      when Tasking_Error => Show ("task");
   end;
end Cleanups;
