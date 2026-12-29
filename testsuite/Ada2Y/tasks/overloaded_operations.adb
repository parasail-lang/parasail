--  Overloaded protected operations, called from outside of the package
with Ada.Text_IO; use Ada.Text_IO;
procedure Overloaded_Operations is
   package P is
      protected type T is
         procedure Add (N : Integer := 1);
         procedure Add (Text : String);
      end T;
      type I is limited interface;
      procedure Add (C : in out I; N : Integer := 1) is abstract;
      procedure Add (C : in out I; Text : String) is abstract;
      protected type U is new I with
         procedure Add (N : Integer := 1);
         procedure Add (Text : String);
      end U;
   end P;
   package body P is
      protected body T is
         procedure Add (N : Integer := 1) is begin Put_Line (N'Image); end Add;
         procedure Add (Text : String) is begin Put_Line (Text); end Add;
      end T;
      protected body U is
         procedure Add (N : Integer := 1) is begin Put_Line (N'Image); end Add;
         procedure Add (Text : String) is begin Put_Line (Text); end Add;
      end U;
   end P;
   G : P.T; H : P.U;
begin
   G.Add ("a"); G.Add (2); G.Add;
   H.Add ("b"); H.Add (3);
end Overloaded_Operations;
