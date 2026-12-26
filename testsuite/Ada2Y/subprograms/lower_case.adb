--  All in lower case, though the front end itself refers to Ada.Finalization,
--  Finalize, Ada.Streams and so on.  See Note_Attribute_Spellings.
with ada.streams; with ada.finalization; with ada.text_io; with ada.containers.vectors; with ada.tags; with ada.exceptions;
procedure lower_case is
   package p is
      type t is new ada.finalization.controlled with record n : integer := 1; end record;
      overriding procedure finalize (x : in out t);
   end p;
   package body p is
      procedure finalize (x : in out t) is begin ada.text_io.put_line ("bye" & x.n'image); end finalize;
   end p;
   package v is new ada.containers.vectors (positive, integer);
   l : v.vector;
   x : p.t;
begin
   l.append (4); l.append (5);
   for e of l loop ada.text_io.put_line (e'image); end loop;
   ada.text_io.put_line (ada.tags.expanded_name (p.t'tag));
   raise constraint_error with "oops";
exception
   when e : constraint_error => ada.text_io.put_line (ada.exceptions.exception_message (e));
end lower_case;
