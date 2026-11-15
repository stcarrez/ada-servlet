-----------------------------------------------------------------------
--  servlet-responses-sc -- Servlet Responses on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------
with Util.Strings;
package body Servlet.Responses.SC is

   use Ada.Strings.Unbounded;
   use HTTP_Server;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   overriding
   procedure Initialize (Resp : in out Response) is
   begin
      Resp.Content.Initialize (Output => Resp'Unchecked_Access,
                               Size   => 256 * 1024);
      Resp.Stream := Resp.Content'Unchecked_Access;
   end Initialize;

   --  ------------------------------
   --  Write the buffer array to the output stream.
   --  ------------------------------
   overriding
   procedure Write (Stream : in out Response;
                    Buffer : in Ada.Streams.Stream_Element_Array) is
      Content : String (1 .. Buffer'Length);
      for Content'Address use Buffer'Address;
   begin
      Append (Stream.Data, Content);
   end Write;

   --  ------------------------------
   --  Flush the buffer (if any) to the sink.
   --  ------------------------------
   overriding
   procedure Flush (Stream : in out Response) is
   begin
      null;
   end Flush;

   --  ------------------------------
   --  Get the reason phrase associated with the HTTP status code.
   --  ------------------------------
   function Reason_Phrase (Status : in Natural) return String is
   begin
      case Status is
         when 100 =>
            return "Continue";
         when 101 =>
            return "Switching Protocols";
         when 200 =>
            return "OK";
         when 201 =>
            return "Created";
         when 202 =>
            return "Accepted";
         when 203 =>
            return "Non-Authoritative Information";
         when 204 =>
            return "No Content";
         when 205 =>
            return "Reset Content";
         when 206 =>
            return "Partial Content";
         when 301 =>
            return "Moved Permanently";
         when 302 =>
            return "Found";
         when 303 =>
            return "See Other";
         when 304 =>
            return "Not Modified";
         when 305 =>
            return "Use Proxy";
         when 307 =>
            return "Temporary Redirect";
         when 400 =>
            return "Bad Request";
         when 401 =>
            return "Unauthorized";
         when 402 =>
            return "Payment Required";
         when 403 =>
            return "Forbidden";
         when 404 =>
            return "Not Found";
         when 405 =>
            return "Method Not Allowed";
         when 406 =>
            return "Not Acceptable";
         when 408 =>
            return "Request Timeout";
         when 409 =>
            return "Conflict";
         when 410 =>
            return "Gone";
         when 411 =>
            return "Length Required";
         when 413 =>
            return "Request Entity Too Large";
         when 415 =>
            return "Unsupported Media Type";
         when 500 =>
            return "Internal Server Error";
         when 501 =>
            return "Not Implemented";
         when 502 =>
            return "Bad Gateway";
         when 503 =>
            return "Service Unavailable";
         when 504 =>
            return "Gateway Timeout";
         when others =>
            return Util.Strings.Image (Status) & " Unknown";
      end case;
   end Reason_Phrase;

   --  ------------------------------
   --  Iterate over the response headers and executes the <b>Process</b> procedure.
   --  ------------------------------
   overriding
   procedure Iterate_Headers (Resp    : in Response;
                              Process : not null access
                                procedure (Name  : in String;
                                           Value : in String)) is

      procedure Process_Wrapper (Position : in Util.Strings.Maps.Cursor);

      procedure Process_Wrapper (Position : in Util.Strings.Maps.Cursor) is
      begin
         Process.all (Name  => Util.Strings.Maps.Key (Position),
                      Value => Util.Strings.Maps.Element (Position));
      end Process_Wrapper;

   begin
      Resp.Headers.Iterate (Process => Process_Wrapper'Access);
   end Iterate_Headers;

   --  ------------------------------
   --  Returns a boolean indicating whether the named response header has already
   --  been set.
   --  ------------------------------
   overriding
   function Contains_Header (Resp : in Response;
                             Name : in String) return Boolean is
   begin
      return Resp.Headers.Contains (Name);
   end Contains_Header;

   --  ------------------------------
   --  Sets a response header with the given name and value. If the header had already
   --  been set, the new value overwrites the previous one. The containsHeader
   --  method can be used to test for the presence of a header before setting its value.
   --  ------------------------------
   overriding
   procedure Set_Header (Resp  : in out Response;
                         Name  : in String;
                         Value : in String) is
   begin
      Resp.Headers.Include (Name, Value);
   end Set_Header;

   --  ------------------------------
   --  Adds a response header with the given name and value.
   --  This method allows response headers to have multiple values.
   --  ------------------------------
   overriding
   procedure Add_Header (Resp  : in out Response;
                         Name  : in String;
                         Value : in String) is
   begin
      if Resp.Headers.Contains (Name) then
         Resp.Headers.Include (Name, Resp.Headers.Element (Name) & CRLF & Value);
      else
         Resp.Headers.Insert (Name, Value);
      end if;
   end Add_Header;

   --  ------------------------------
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
   --  ------------------------------
   overriding
   procedure Send_Redirect (Resp     : in out Response;
                            Location : in String) is
   begin
      Response'Class (Resp).Set_Status (SC_FOUND);
      Response'Class (Resp).Set_Header (Name  => "Location",
                                        Value => Location);
      Resp.Redirect := True;
   end Send_Redirect;

   --  ------------------------------
   --  Set the HTTP client connection on which the response is sent.
   --  ------------------------------
   procedure Set_Client (Resp   : in out Response;
                         Client : access HTTP_Server.HTTP_Client'Class) is
   begin
      Resp.Client := Client;
   end Set_Client;

   --  ------------------------------
   --  Send the response on the HTTP client connection.
   --  ------------------------------
   procedure Send_Response (Resp : in out Response) is
      C       : HTTP_Client renames HTTP_Client (Resp.Client.all);
      Get     : constant Boolean := Get_Method (C) /= HTTP_HEAD;
      CT      : constant String := Resp.Get_Content_Type;

      procedure Send_Header (Position : in Util.Strings.Maps.Cursor);

      procedure Send_Header (Position : in Util.Strings.Maps.Cursor) is
      begin
         Send (C, Util.Strings.Maps.Key (Position) & ": "
              & Util.Strings.Maps.Element (Position) & CRLF);
      end Send_Header;
   begin
      Resp.Content.Flush;
      Send_Status_Line (C, Resp.Get_Status, Reason_Phrase (Resp.Get_Status));
      Send_Date (C);
      Send_Server (C);
      if CT'Length > 0 then
         Send (C, "Content-Type: " & CT & CRLF);
      else
         Send_Content_Type (C);
      end if;
      if not Resp.Headers.Is_Empty then
         Resp.Headers.Iterate (Process => Send_Header'Access);
      end if;
      if Get then
         Accumulate_Body (C, To_String (Resp.Data));
         Send_Body (C, Get => True);
      else
         --  HEAD request: send the headers only.
         Send_Length (C, Length (Resp.Data));
         Send (C, CRLF);
      end if;
   end Send_Response;

end Servlet.Responses.SC;
