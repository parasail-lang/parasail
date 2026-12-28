--  Names of the run-time library that the front end looks up itself can be
--  written in lower case, also where they are seen first
with ada.text_io; use ada.text_io;
with ada.streams;
with ada.strings.text_buffers;
with ada.task_identification;
with ada.strings.unbounded;
with ada.containers.doubly_linked_lists;
procedure lower_names is

   package points is
      type point is private;
      procedure show
        (buffer : in out ada.strings.text_buffers.root_buffer_type'class;
         arg    : in point);
      procedure put
        (stream : not null access ada.streams.root_stream_type'class;
         item   : in point);
      for point'write use put;
      function make (x : integer) return point;
   private
      type point is record
         x : integer := 0;
      end record
        with put_image => show;
      function make (x : integer) return point is ((x => x));
   end points;

   package body points is
      procedure show
        (buffer : in out ada.strings.text_buffers.root_buffer_type'class;
         arg    : in point) is
      begin
         buffer.put ("<" & arg.x'image & ">");
      end show;

      procedure put
        (stream : not null access ada.streams.root_stream_type'class;
         item   : in point) is
      begin
         integer'write (stream, item.x);
      end put;
   end points;

   package int_lists is new ada.containers.doubly_linked_lists (integer);
   use type ada.task_identification.task_id;

   task type worker;
   task body worker is begin null; end worker;
   w : worker;
   l : int_lists.list;
   u : constant ada.strings.unbounded.unbounded_string :=
     ada.strings.unbounded.to_unbounded_string ("text");
begin
   put_line (points.make (3)'image);
   put_line (u'image);
   l.append (1);
   l.append (2);
   for c in l.iterate loop
      put (int_lists.element (c)'image);
   end loop;
   for e of l loop
      put (e'image);
   end loop;
   new_line;
   put_line (boolean'image
     (w'identity /= ada.task_identification.null_task_id));
end lower_names;
