with Glib;
package Ulib is
   type Small is range 1 .. 100;
   package SIO is new Glib.Int_IO (Small);
   function SId is new Glib.Id (Small);
end Ulib;
