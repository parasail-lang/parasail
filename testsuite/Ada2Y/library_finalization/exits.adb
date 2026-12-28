--  Ways to leave a scope normally
with Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;
procedure Exits is

   package Types is
      type Obj (Id : Integer) is new Ada.Finalization.Controlled with
        record
           Copy : Boolean := False;
        end record;
      procedure Adjust (X : in out Obj);
      procedure Finalize (X : in out Obj);
      function Make (Id : Integer) return Obj;
   end Types;

   package body Types is
      procedure Adjust (X : in out Obj) is
      begin
         X.Copy := True;
      end Adjust;

      procedure Finalize (X : in out Obj) is
      begin
         Put (X.Id'Image & (if X.Copy then "c" else ""));
      end Finalize;

      function Make (Id : Integer) return Obj is
      begin
         return X : Obj (Id);
      end Make;
   end Types;
   use Types;

   procedure Leave_Loops (Limit : Integer) is
      A : Obj (1);
   begin
      Outer :
      for I in 1 .. 2 loop
         declare
            B : Obj (10 * I);
         begin
            for J in 1 .. 3 loop
               declare
                  C : Obj (10 * I + J);
               begin
                  exit when J = Limit;
                  exit Outer when 10 * I + J = Limit;
                  if Limit = 100 * I + J then
                     return;
                  end if;
               end;
               Put (";");
            end loop;
            Put (" end" & B.Id'Image);
         end;
      end loop Outer;
      Put (" done");
   end Leave_Loops;

   procedure Jump is
      Again : Boolean := True;
   begin
      <<Start>>
      declare
         A : Obj (1);
      begin
         declare
            B : Obj (2);
         begin
            if Again then
               Again := False;
               goto Start;
            end if;
         end;
         goto Finish;
      end;
      <<Finish>>
      Put (" finish");
   end Jump;

   function Result_From_Block (Early : Boolean) return Obj is
      A : Obj (1);
   begin
      declare
         B : Obj (2);
         R : constant Obj := Make (3);
      begin
         if Early then
            return R;
         end if;
      end;
      return Make (4);
   end Result_From_Block;

   function Id_Of (X : Obj) return Integer is (X.Id);

   function Recursive (N : Integer) return Integer is
      A : Obj (N);
   begin
      return (if N = 0 then 0 else 1 + Recursive (N - 1));
   end Recursive;

   procedure Enclosing is
      A : Obj (1);

      procedure Inner is
         B : Obj (1);
      begin
         A := B;
         Put (" inner");
      end Inner;
   begin
      Inner;
      Put (" left");
   end Enclosing;

begin
   Enclosing;
   New_Line;
   for Limit in 2 .. 3 loop
      Leave_Loops (Limit);
      New_Line;
   end loop;
   Leave_Loops (12);
   New_Line;
   Leave_Loops (202);
   New_Line;
   Jump;
   New_Line;
   Put (" ->" & Id_Of (Result_From_Block (True))'Image);
   New_Line;
   Put (" ->" & Id_Of (Result_From_Block (False))'Image);
   New_Line;
   Put (" ->" & Recursive (3)'Image);
   New_Line;
end Exits;
