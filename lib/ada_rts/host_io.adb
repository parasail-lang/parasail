with Ada.IO_Exceptions; use Ada.IO_Exceptions;
package body Host_IO is

   procedure Check (Status : Integer) is
   begin
      if Status < 0 then
         case -Status is
            when Status_Err => raise Status_Error;
            when Mode_Err   => raise Mode_Error;
            when Name_Err   => raise Name_Error;
            when Use_Err    => raise Use_Error;
            when Device_Err => raise Device_Error;
            when End_Err    => raise End_Error;
            when Data_Err   => raise Data_Error;
            when others     => raise Layout_Error;
         end case;
      end if;
   end Check;

   function Text_Of (Result : Univ_String) return String is
      S : constant String := Standard."from_univ" (Result);
   begin
      Check (-Character'Pos (S (S'First)));
      return S (S'First + 1 .. S'Last);
   end Text_Of;

end Host_IO;
