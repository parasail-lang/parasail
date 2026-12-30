with Ada.IO_Exceptions; use Ada.IO_Exceptions;
package body Host_IO is

   procedure Check (Status : Integer; Message : String := "") is
   begin
      if Status < 0 then
         case -Status is
            when Status_Err => raise Status_Error with Message;
            when Mode_Err   => raise Mode_Error with Message;
            when Name_Err   => raise Name_Error with Message;
            when Use_Err    => raise Use_Error with Message;
            when Device_Err => raise Device_Error with Message;
            when End_Err    => raise End_Error with Message;
            when Data_Err   => raise Data_Error with Message;
            when others     => raise Layout_Error with Message;
         end case;
      end if;
   end Check;

   function Text_Of (Result : Univ_String) return String is
      S : constant String := Standard."from_univ" (Result);
   begin
      if S (S'First) /= Character'Val (0) then
         Check (-Character'Pos (S (S'First)), S (S'First + 1 .. S'Last));
      end if;
      return S (S'First + 1 .. S'Last);
   end Text_Of;

end Host_IO;
