-----------------------------------------------------------------------
--  servlet-responses-sc -- Servlet Responses on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Ada.Streams;
with Ada.Strings.Unbounded;

with GNAT.Sockets.Connection_State_Machine.HTTP_Server;

with Util.Strings.Maps;
with Util.Streams;
with Util.Streams.Texts;
package Servlet.Responses.SC is

   package HTTP_Server renames GNAT.Sockets.Connection_State_Machine.HTTP_Server;

   type Response is new Servlet.Responses.Response and Util.Streams.Output_Stream with private;

   --  Write the buffer array to the output stream.
   overriding
   procedure Write (Stream : in out Response;
                    Buffer : in Ada.Streams.Stream_Element_Array);

   --  Flush the buffer (if any) to the sink.
   overriding
   procedure Flush (Stream : in out Response);

   --  Iterate over the response headers and executes the <b>Process</b> procedure.
   overriding
   procedure Iterate_Headers (Resp    : in Response;
                              Process : not null access
                                procedure (Name  : in String;
                                           Value : in String));

   --  Returns a boolean indicating whether the named response header has already
   --  been set.
   overriding
   function Contains_Header (Resp : in Response;
                             Name : in String) return Boolean;

   --  Sets a response header with the given name and value. If the header had already
   --  been set, the new value overwrites the previous one. The containsHeader
   --  method can be used to test for the presence of a header before setting its value.
   overriding
   procedure Set_Header (Resp  : in out Response;
                         Name  : in String;
                         Value : in String);

   --  Adds a response header with the given name and value.
   --  This method allows response headers to have multiple values.
   overriding
   procedure Add_Header (Resp  : in out Response;
                         Name  : in String;
                         Value : in String);

   --  Sends a temporary redirect response to the client using the specified redirect
   --  location URL. This method can accept relative URLs; the servlet container must
   --  convert the relative URL to an absolute URL before sending the response to the
   --  client. If the location is relative without a leading '/' the container
   --  interprets it as relative to the current request URI. If the location is relative
   --  with a leading '/' the container interprets it as relative to the servlet
   --  container root.
   --
   --  If the response has already been committed, this method throws an
   --  IllegalStateException. After using this method, the response should be
   --  considered to be committed and should not be written to.
   overriding
   procedure Send_Redirect (Resp     : in out Response;
                            Location : in String);

   --  Get the reason phrase associated with the HTTP status code.
   function Reason_Phrase (Status : in Natural) return String;

   --  Set the HTTP client connection on which the response is sent.
   procedure Set_Client (Resp   : in out Response;
                         Client : access HTTP_Server.HTTP_Client'Class);

   --  Send the response on the HTTP client connection.
   procedure Send_Response (Resp : in out Response);

private

   overriding
   procedure Initialize (Resp : in out Response);

   type Response is new Servlet.Responses.Response and Util.Streams.Output_Stream with record
      Client   : access HTTP_Server.HTTP_Client'Class;
      Content  : aliased Util.Streams.Texts.Print_Stream;
      Data     : Ada.Strings.Unbounded.Unbounded_String;
      Headers  : Util.Strings.Maps.Map;
      Redirect : Boolean := False;
   end record;

end Servlet.Responses.SC;
