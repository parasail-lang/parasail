with Report; use Report;
procedure Unhandled_Check is
   X : Integer := 0;
   procedure T (N : Integer) is
   begin
      Comment ("in T" & Integer'Image (N));
      if N = 6 then
         Comment ("in 6");
         X := 5 / Ident_Int (0);
      end if;
      Comment ("end");
   exception
      when Constraint_Error => Comment ("CE ok" & Integer'Image (N)); X := 0;
   end T;
begin
   T (1); T (6);
   X := 5 / Ident_Int (0);
end Unhandled_Check;
