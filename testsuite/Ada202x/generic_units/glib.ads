package Glib is
   type File is limited private;
   generic
      type Num is range <>;
   package Int_IO is
      Default_Width : Integer := Num'Width;
      procedure Put (F : File; X : Num; W : Integer := Default_Width);
      procedure Put (X : Num; W : Integer := Default_Width);
      generic
         with procedure Act (N : Num);
      procedure Iterate (Lo, Hi : Num);
   end Int_IO;
   generic
      type T is private;
   function Id (X : T) return T;
   procedure Raw (S : String);
   procedure Set (F : in out File; N : Integer);
private
   type File is record
      N : Integer := 42;
   end record;
end Glib;
