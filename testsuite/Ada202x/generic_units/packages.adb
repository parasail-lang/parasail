--  Instances of a local generic package

with Report;
use Report;
procedure Packages is
   generic
      type Num is range <>;
      Dflt : Integer := 3;
   package IO is
      W : Integer := Dflt;
      procedure Show (Item : Num);
      procedure Get (Item : out Num);
   end IO;
   package body IO is
      procedure Show (Item : Num) is
      begin
         Comment (Integer'Image (Integer (Item)) & Integer'Image (W));
      end Show;
      procedure Get (Item : out Num) is
      begin
         Item := Num (5);
      end Get;
   end IO;
   type Small is range 1 .. 10;
   X : Small := 4;
   package SIO is new IO (Small);
   package IIO is new IO (Integer, 9);
   use IIO;
begin
   SIO.Show (X);
   SIO.Get (X);
   SIO.Show (X);
   Show (77);
   SIO.W := 8;
   SIO.Show (X);
   IIO.Show (2);
end Packages;
