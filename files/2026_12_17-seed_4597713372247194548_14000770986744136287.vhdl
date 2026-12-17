-- Seed: 4597713372247194548,14000770986744136287

entity gxpaem is
  port (vaixnjq : inout time);
end gxpaem;

architecture vyfbc of gxpaem is
  
begin
  
end vyfbc;

entity oalwko is
  port (dnod : in time);
end oalwko;

architecture auyl of oalwko is
  signal xeulqhbs : time;
  signal g : time;
  signal otin : time;
  signal h : time;
begin
  rgdixug : entity work.gxpaem
    port map (vaixnjq => h);
  m : entity work.gxpaem
    port map (vaixnjq => otin);
  qrevxiyc : entity work.gxpaem
    port map (vaixnjq => g);
  wnaynl : entity work.gxpaem
    port map (vaixnjq => xeulqhbs);
end auyl;

entity upcrvnu is
  port (ybxwxnsuf : out integer_vector(0 downto 2); oie : inout time; rjaul : in boolean_vector(1 downto 2));
end upcrvnu;

architecture fwyl of upcrvnu is
  
begin
  risw : entity work.oalwko
    port map (dnod => oie);
  w : entity work.gxpaem
    port map (vaixnjq => oie);
end fwyl;



-- Seed after: 5306542506291804082,14000770986744136287
