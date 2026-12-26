--  If and case statements and expressions, membership tests and blocks
with Ada.Text_IO; use Ada.Text_IO;
procedure Choices is
   type Month is
     (Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec);
   subtype Summer is Month range Jun .. Aug;

   function Days (M : Month; Leap : Boolean := False) return Positive is
     (case M is
         when Apr | Jun | Sep | Nov => 30,
         when Feb => (if Leap then 29 else 28),
         when others => 31);

   function Kind (C : Character) return String is
   begin
      case C is
         when 'a' | 'e' | 'i' | 'o' | 'u' => return "vowel";
         when 'b' .. 'd' | 'f' .. 'h' | 'j' .. 'n' | 'p' .. 't' | 'v' .. 'z' =>
            return "consonant";
         when '0' .. '9' => return "digit";
         when others => null;
      end case;
      return "other";
   end Kind;

   Total : Natural := 0;
begin
   for M in Month loop
      Total := Total + Days (M);
   end loop;
   Put_Line (Total'Image & Days (Feb, Leap => True)'Image);
   Put_Line (Kind ('e') & " " & Kind ('x') & " " & Kind ('7') & " " &
             Kind ('?'));
   for M in Apr .. Sep loop
      if M in Summer then
         Put ("S");
      elsif M not in Summer and then M in Apr | Sep then
         Put ("*");
      else
         Put (".");
      end if;
   end loop;
   New_Line;
   declare
      Total : constant String := "inner";
   begin
      Put_Line (Total & Choices.Total'Image);
   end;
   if (for all M in Summer => Days (M) >= 30)
     and then (for some M in Month => Days (M) = 28)
     and then not (for some M in Month => Days (M) > 31)
   then
      Put_Line ("quantified");
   end if;
end Choices;
