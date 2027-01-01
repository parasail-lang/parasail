with Lq; use Lq;
separate (Subunits)
package body S is
   procedure Deep is separate;
   procedure Go is
   begin
      Deep;
      Put_Line (X'Image);
   end Go;
end S;
