package body Steps is
   procedure Finally is
   begin
      if Finish /= null then
         Finish.all;
      end if;
   end Finally;

   procedure Each (Process : not null access procedure (X : Integer)) is
   begin
      for I in 1 .. 3 loop
         Process (I);
      end loop;
   end Each;

   procedure Add (X : Integer) is
   begin
      Sum := Sum + X;
   end Add;
end Steps;
