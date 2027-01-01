--  Exceptions raised by a return statement reach the handlers around it
with Ada.Text_IO; use Ada.Text_IO; with Ada.Finalization;
procedure Handled_Returns is
   My : exception;
   Level : Integer := 0;
   type T is new Ada.Finalization.Controlled with record N : Integer := 0; end record;
   overriding procedure Finalize (X : in out T) is
   begin if X.N /= 0 then Put_Line ("fin" & X.N'Image); end if; end;
   function Mk (N : Integer) return T is (Ada.Finalization.Controlled with N => N);
   function Bad (N : Integer) return T is
   begin if N > 0 then raise My; end if; return Mk (N); end;
   function Expr (N : Integer) return T is
   begin
      begin
         return Bad (N);
      exception when My => Put_Line ("handler 1"); return Mk (1);
      end;
   end Expr;
   function Ext (N : Integer) return T is
   begin
      begin
         return X : T := Mk (N) do
            if N = 2 then raise My; end if;
            X.N := 10;
         end return;
      exception when My => Put_Line ("handler 2"); return Mk (3);
      end;
   exception when others => Put_Line ("no"); raise;
   end Ext;
   function Inner (N : Integer) return Integer is
   begin
      begin
         begin
            return Integer'(if N = 1 then raise My else N);
         exception when Constraint_Error => return 1;
         end;
      exception when My => Put_Line ("middle"); return 5 / (N - 1);
      end;
   exception when Constraint_Error => Put_Line ("outermost"); return 6;
   end Inner;
   function Post (N : Integer) return Integer with Post => Post'Result > 0;
   function Post (N : Integer) return Integer is
   begin
      begin return N; exception when others => Put_Line ("inside"); return 1; end;
   end Post;
   function In_Loop return Integer is
   begin
      for I in 1 .. 3 loop
         begin
            return 6 / (I - 2) + (if I = 1 then raise My else 0);
         exception when My => Put_Line ("again"); when Constraint_Error => Put_Line ("zero");
         end;
      end loop;
      return 0;
   end In_Loop;
begin
   declare X : T := Expr (1); begin Put_Line ("X" & X.N'Image); end;
   declare X : T := Ext (2); begin Put_Line ("X" & X.N'Image); end;
   declare X : T := Ext (4); begin Put_Line ("X" & X.N'Image); end;
   Put_Line (Inner (1)'Image); Put_Line (Inner (2)'Image);
   Put_Line (Post (2)'Image);
   Put_Line (In_Loop'Image);
end Handled_Returns;
