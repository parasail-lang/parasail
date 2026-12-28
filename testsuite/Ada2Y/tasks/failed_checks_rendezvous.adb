with Ada.Text_IO; use Ada.Text_IO;
--  A failed check ends a rendezvous, for the task as well as for the caller
procedure Failed_Checks_Rendezvous is
   Zero : Integer := 0;
   Seen : Boolean := False with Volatile;
   task T is
      entry Fail;
      entry Fine;
   end T;
   task body T is
   begin
      begin
         accept Fail do
            Zero := 1 / Zero;
         end Fail;
      exception
         when Constraint_Error => Seen := True;
      end;
      accept Fine;
   end T;
   protected P is
      entry Never;
      procedure Close;
   private
      D : Integer := 1;
   end P;
   protected body P is
      entry Never when 1 / D > 5 is begin null; end Never;
      procedure Close is begin D := 0; end Close;
   end P;
   task Closer is
      entry Go;
   end Closer;
   task body Closer is
   begin
      accept Go;
      delay 0.1;
      begin
         P.Close;
      exception when others => Put_Line ("closer");
      end;
   end Closer;
begin
   begin
      T.Fail;
   exception
      when Constraint_Error => Put_Line ("in caller");
   end;
   T.Fine;
   Put_Line ("in task: " & Seen'Image);
   Closer.Go;
   begin
      P.Never;
   exception
      when Program_Error => Put_Line ("barrier failed");
   end;
end Failed_Checks_Rendezvous;
