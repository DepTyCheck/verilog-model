-- Seed: 17218446983968313610,11247572906553390835

entity oays is
  port (jjxdmdatkw : in integer);
end oays;

architecture fqwprlmvhm of oays is
  
begin
  
end fqwprlmvhm;

entity exwikzje is
  port (rvjckq : in integer; yi : buffer integer; lkjcks : in time);
end exwikzje;

architecture jujz of exwikzje is
  signal zhx : integer;
  signal hb : integer;
begin
  loqfz : entity work.oays
    port map (jjxdmdatkw => rvjckq);
  j : entity work.oays
    port map (jjxdmdatkw => yi);
  qvujdw : entity work.oays
    port map (jjxdmdatkw => hb);
  tr : entity work.oays
    port map (jjxdmdatkw => zhx);
  
  -- Single-driven assignments
  yi <= hb;
  hb <= yi;
end jujz;

entity xltt is
  port (obpc : inout time; gzoisb : buffer bit; iftumjd : buffer boolean_vector(1 downto 1));
end xltt;

architecture dnvmmh of xltt is
  signal grbzngpq : integer;
  signal oqzixq : time;
  signal iucf : integer;
  signal krdby : integer;
  signal chwox : integer;
begin
  wnu : entity work.oays
    port map (jjxdmdatkw => chwox);
  qoyt : entity work.oays
    port map (jjxdmdatkw => krdby);
  lnxej : entity work.exwikzje
    port map (rvjckq => iucf, yi => chwox, lkjcks => oqzixq);
  iljfrpss : entity work.oays
    port map (jjxdmdatkw => grbzngpq);
  
  -- Single-driven assignments
  iftumjd <= iftumjd;
end dnvmmh;

entity cmcnuo is
  port (zfcltcl : linkage time; kiytwsg : inout integer_vector(1 downto 1));
end cmcnuo;

architecture ipiqlbkr of cmcnuo is
  signal xmf : integer;
  signal gfh : integer;
begin
  nu : entity work.oays
    port map (jjxdmdatkw => gfh);
  e : entity work.oays
    port map (jjxdmdatkw => xmf);
  
  -- Single-driven assignments
  gfh <= 8#5#;
end ipiqlbkr;



-- Seed after: 7441384603245096795,11247572906553390835
