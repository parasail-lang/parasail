--  Finalization when leaving scopes in various ways
with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Cleanup is
   package Guards is
      type Guard (Name : Character) is
        new Ada.Finalization.Limited_Controlled with null record;
      overriding procedure Initialize (G : in out Guard);
      overriding procedure Finalize (G : in out Guard);
   end Guards;
   package body Guards is
      procedure Initialize (G : in out Guard) is
      begin Put ("+" & G.Name); end Initialize;
      procedure Finalize (G : in out Guard) is
      begin Put ("-" & G.Name); end Finalize;
   end Guards;
   use Guards;
   Oops : exception;

   function Early (N : Integer) return Integer is
      A : Guard ('a');
   begin
      if N = 1 then
         return 1;
      end if;
      declare
         B : Guard ('b');
      begin
         return 2;
      end;
   end Early;

   procedure Fails is
      C : Guard ('c');
      D : Guard ('d');
   begin
      raise Oops;
   end Fails;
begin
   Put_Line (Early (1)'Image);
   Put_Line (Early (2)'Image);
   begin
      Fails;
   exception
      when Oops => Put_Line (" oops");
   end;
   for I in 1 .. 3 loop
      declare
         E : Guard (Character'Val (Character'Pos ('0') + I));
      begin
         exit when I = 2;
      end;
   end loop;
   New_Line;
end Cleanup;
