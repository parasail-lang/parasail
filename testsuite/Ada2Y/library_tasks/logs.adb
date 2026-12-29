with Ada.Text_IO;
package body Logs is
   procedure Finalize (X : in out Noisy) is
   begin
      Ada.Text_IO.Put_Line ("finalize" & X.Id'Image & H.C.Get'Image);
   end Finalize;
   protected body Cell is
      procedure Set (N : Integer) is
      begin
         Value := N;
      end Set;
      function Get return Integer is (Value);
   end Cell;
   function Read (R : in out Child) return Integer is
   begin
      R.C.Set (R.C.Get + 1);
      return R.C.Get;
   end Read;
end Logs;
