--  Generic units in a library package

with Report;
use Report;
with Glib, Ulib;
use Glib;
procedure Library is
   type My is range -5 .. 5;
   package MIO is new Int_IO (My);
   use MIO;
   package Lib renames Ulib;
   F : Glib.File;
   procedure Show (N : My) is
   begin
      Put (N, 9);
   end Show;
   procedure All_My is new MIO.Iterate (Show);
begin
   Put (3);
   Put (F, 2, 1);
   Set (F, 6);
   MIO.Put (F, 2);
   MIO.Default_Width := 11;
   Put (F, 1);
   All_My (1, 3);
   Ulib.SIO.Put (77);
   Lib.SIO.Put (F, 78);
   Ulib.SIO.Put (Ulib.SId (5));
end Library;
