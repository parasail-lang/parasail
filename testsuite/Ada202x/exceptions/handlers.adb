with Report; use Report;
procedure Handlers is
   E1, E2, E3 : exception;
   function F (N : Integer) return Integer is
   begin
      if N = 0 then raise E1; end if;
      return F (N - 1) + 1;
   end F;
   procedure Q (N : Integer) is
   begin
      if N = 1 then raise E1; elsif N = 2 then raise E2; else raise E3; end if;
   exception
      when E1 | E2 => Comment ("Q reraises"); raise;
      when E3 => Comment ("E3 to E1"); raise E1;
   end Q;
   function G return Integer is
   begin
      raise E2;
   exception
      when E1 => return 1;
      when others => return 7;
   end G;
   X : Integer := 0;
begin
   begin
      X := F (10);
      Comment ("WRONG");
   exception
      when E2 => Comment ("WRONG E2");
      when E1 => Comment ("ok 1");
   end;
   for I in 1 .. 3 loop
      begin
         Q (I);
         Comment ("WRONG");
      exception
         when E1 => Comment ("got E1");
         when E2 => Comment ("got E2");
         when E3 => Comment ("WRONG");
      end;
   end loop;
   if G /= 7 then Comment ("WRONG G"); end if;
   begin
      begin
         raise E3;
      exception
         when E1 => Comment ("WRONG");
      end;
      Comment ("WRONG");
   exception
      when E3 => Comment ("unmatched ok");
   end;
   for I in 1 .. 1000 loop
      begin
         X := F (3);
      exception
         when others => null;
      end;
   end loop;
   Comment ("loop done");
   for I in 1 .. 3 loop
      begin
         if I = 2 then raise E1; end if;
         Comment ("iter");
      exception when E1 => exit;
      end;
   end loop;
   Comment ("after exit");
end Handlers;
