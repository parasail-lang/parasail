with Ada.Text_IO; use Ada.Text_IO;
procedure Exact is
   Tenth : constant := 0.1;
   Third : constant := 1.0 / 3.0;
   Huge  : constant := 1.0E400;
   Big   : constant := 2.0 ** 100;
   Sum   : constant Long_Float := 0.1 + 0.2;
   Plain : constant Long_Float := 0.3;

   type Fix is delta 0.1 + 0.2 range 0.0 .. 30.0;
   for Fix'Small use 0.1 + 0.2;

   type My_Float is new Long_Float;
   function "+" (L, R : My_Float) return My_Float is (7.0);
   User : constant My_Float := 0.1 + 0.2;
   N    : constant := 0.1 + 0.2;  --  Only predefined operators here

   procedure Show (Name : String; Value : Boolean) is
   begin
      Put_Line (Name & ": " & Value'Image);
   end Show;
begin
   Show ("sum", Tenth + 0.2 = 0.3);
   Show ("third", Third * 3.0 = 1.0);
   Show ("power", Tenth ** 3 = 0.001 and Tenth ** (-3) = 1000.0);
   Show ("huge", Huge / 1.0E399 = 10.0 and Huge > Huge / 2.0);
   Show ("big", Big + 1.0 > Big);
   Show ("constant", Sum = Plain);
   Show ("membership", 0.3 in Tenth .. Tenth + 0.2 and 0.3 not in 0.1 | 0.2);
   Show ("small", Fix'Small = 0.3);
   Show ("user's operator", User = 7.0);
   Show ("number declaration", N = 0.3);
   case Tenth + 0.2 = 0.3 is
      when True  => Put_Line ("static");
      when False => Put_Line ("wrong");
   end case;
   Put_Line (Integer'Image (Integer (0.49999999999999999999))
             & Integer'Image (Integer (2.5)) & Integer'Image (Integer (-2.5)));
end Exact;
