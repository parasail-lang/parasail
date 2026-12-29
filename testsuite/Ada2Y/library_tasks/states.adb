package body States is
   protected body Box is
      procedure Put (N : Integer) is begin V := N; end Put;
      function Get return Integer is (V);
      entry Never when False is begin null; end Never;
   end Box;
   task body Endless is
   begin
      Box.Never;
   end Endless;
   task body Asker is
   begin
      accept Ask (N : out Integer) do
         N := Box.Get;
         raise Constraint_Error;
      end Ask;
   exception
      when Constraint_Error =>
         accept Ask (N : out Integer) do N := 99; end Ask;
   end Asker;
begin
   Box.Put (42);
end States;
