--  Finalization when exceptions leave compiled frames
with Ada.Finalization;
with Ada.Exceptions; use Ada.Exceptions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Unwinding is
   package Types is
      type Obj (Id : Integer) is new Ada.Finalization.Limited_Controlled
        with record
           Fails : Boolean := False;
        end record;
      procedure Finalize (X : in out Obj);
   end Types;
   package body Types is
      procedure Finalize (X : in out Obj) is
      begin
         Put (" ~" & Integer'Image (X.Id));
         begin
            if X.Id = 7 then
               raise Constraint_Error;
            end if;
         exception
            when Constraint_Error => Put (" handled");
         end;
         if X.Fails then
            raise Program_Error with "finalize";
         end if;
      end Finalize;
   end Types;
   use Types;
   Err : exception;

   procedure Deep (N : Natural) is
      X : Obj (N);
   begin
      if N = 0 then
         raise Err with "deep";
      end if;
      Deep (N - 1);
   end Deep;

   procedure Handler_In_Between (N : Natural) is
      X : Obj (N);
   begin
      declare
         Y : Obj (N + 10);
      begin
         Deep (2);
      exception
         when Err => Put (" between"); raise;
      end;
   end Handler_In_Between;

   function Zero return Integer is (0);

   procedure Check is
      X : Obj (30);
      A : array (1 .. 3) of Integer := (others => 1);
      I : Integer := Zero;
   begin
      A (I) := 2;
      Put_Line ("not here" & A (1)'Image);
   end Check;

   procedure Failing_Normally is
      X : Obj (50);
      Y : Obj (51);
      Z : Obj (52);
   begin
      Y.Fails := True;
   end Failing_Normally;

   procedure Test (P : access procedure) is
   begin
      P.all;
      New_Line;
      Put_Line ("no exception");
   exception
      when E : others =>
         New_Line;
         Put_Line (if Exception_Identity (E) = Err'Identity then "Err"
                   elsif Exception_Identity (E) = Program_Error'Identity
                     then "Program_Error" else "another");
   end Test;
   procedure Deep_3 is begin Deep (3); end Deep_3;
   procedure Between is begin Handler_In_Between (5); end Between;
   procedure Seven is X : Obj (7); begin raise Err; end Seven;
   Sum : Natural := 0;
   procedure Again (N : Natural) is
      X : Obj (N);
   begin
      if N = 100 then raise Err; end if;
      Again (N + 1);
   exception
      when Err => Sum := Sum + 1; raise;
   end Again;
begin
   Test (Deep_3'Access);
   Test (Between'Access);
   Test (Check'Access);
   Test (Failing_Normally'Access);
   Test (Seven'Access);
   begin
      Again (90);
   exception
      when Err => Put_Line (Sum'Image);
   end;
end Unwinding;
