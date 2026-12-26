--  Controlled types

with Ada.Text_IO;      use Ada.Text_IO;
with Ada.Finalization; use Ada.Finalization;

procedure Scopes is

   package Guards is
      type Guard is new Limited_Controlled with record
         Id : Integer := 0;
      end record;
      overriding procedure Initialize (G : in out Guard);
      overriding procedure Finalize (G : in out Guard);
   end Guards;

   Count : Integer := 0;

   package body Guards is
      procedure Initialize (G : in out Guard) is
      begin
         Count := Count + 1;
         G.Id := Count;
         Put_Line ("enter" & Integer'Image (G.Id));
      end Initialize;

      procedure Finalize (G : in out Guard) is
      begin
         Put_Line ("leave" & Integer'Image (G.Id));
      end Finalize;
   end Guards;

   Oops : exception;

   procedure Work (Fail : Boolean) is
      A, B : Guards.Guard;
   begin
      Put_Line ("working with" & Integer'Image (A.Id) & Integer'Image (B.Id));
      if Fail then
         raise Oops;
      end if;
   end Work;

begin
   Work (Fail => False);
   begin
      Work (Fail => True);
   exception
      when Oops => Put_Line ("oops");
   end;
end Scopes;
