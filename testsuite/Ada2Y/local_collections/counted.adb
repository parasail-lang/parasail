with Ada.Text_IO; use Ada.Text_IO;
package body Counted is
   overriding procedure Finalize (X : in out T) is begin Put_Line ("fin" & X.N'Image); end;
   overriding procedure Finalize (X : in out U) is begin Put_Line ("finU" & X.N'Image); end;
   function Make (N : Integer) return T is begin return X : T do X.N := N; end return; end;
   function Mki (N : Integer) return Int'Class is begin return X : U do X.N := N; end return; end;
end Counted;
