with Report;
package body Glib is
   Calls : Integer := 0;
   procedure Hidden (S : String) is
   begin
      Calls := Calls + 1;
      Report.Comment (S & Integer'Image (Calls));
   end Hidden;
   procedure Raw (S : String) is
   begin
      Hidden (S);
   end Raw;
   procedure Set (F : in out File; N : Integer) is
   begin
      F.N := N;
   end Set;
   package body Int_IO is
      procedure Put (F : File; X : Num; W : Integer := Default_Width) is
      begin
         Raw ("f" & Integer'Image (F.N) & Num'Image (X) & Integer'Image (W));
      end Put;
      procedure Put (X : Num; W : Integer := Default_Width) is
         F : File;
      begin
         Put (F, X, W);
         Hidden ("direct");
      end Put;
      procedure Iterate (Lo, Hi : Num) is
      begin
         for I in Lo .. Hi loop
            Act (I);
         end loop;
      end Iterate;
   end Int_IO;
   function Id (X : T) return T is
   begin
      return X;
   end Id;
end Glib;
