-- Seed: 3647822496507135553,5146137579538277371

entity e is
  port (s : buffer boolean_vector(2 downto 3); zo : inout time; xdr : inout integer; qadjnwhn : linkage time);
end e;

architecture kzuiq of e is
  
begin
  -- Single-driven assignments
  s <= s;
  xdr <= 8#0_4#;
end kzuiq;

entity rn is
  port (dscav : inout integer);
end rn;

architecture uubjynob of rn is
  signal yigckhsbya : time;
  signal htepuiaez : integer;
  signal p : time;
  signal oqhdsmwi : boolean_vector(2 downto 3);
  signal iobh : time;
  signal d : integer;
  signal ciekyhkaa : time;
  signal gznu : boolean_vector(2 downto 3);
begin
  zghlgs : entity work.e
    port map (s => gznu, zo => ciekyhkaa, xdr => d, qadjnwhn => iobh);
  aaliblgr : entity work.e
    port map (s => oqhdsmwi, zo => p, xdr => htepuiaez, qadjnwhn => yigckhsbya);
  
  -- Single-driven assignments
  dscav <= 2#0_0_0#;
end uubjynob;

library ieee;
use ieee.std_logic_1164.all;

entity egjeaq is
  port (elux : out std_logic; ggkdcpe : linkage std_logic_vector(3 downto 4); jgcc : inout character);
end egjeaq;

architecture ad of egjeaq is
  signal fxkhvxqojd : time;
  signal h : integer;
  signal uf : time;
  signal xfnygfe : boolean_vector(2 downto 3);
  signal ulxjhgwii : time;
  signal nui : integer;
  signal cek : time;
  signal ydztiuja : boolean_vector(2 downto 3);
  signal exdfswv : integer;
  signal dqtmo : integer;
begin
  quzj : entity work.rn
    port map (dscav => dqtmo);
  ahgqiyyv : entity work.rn
    port map (dscav => exdfswv);
  fehnefqew : entity work.e
    port map (s => ydztiuja, zo => cek, xdr => nui, qadjnwhn => ulxjhgwii);
  aceofox : entity work.e
    port map (s => xfnygfe, zo => uf, xdr => h, qadjnwhn => fxkhvxqojd);
  
  -- Single-driven assignments
  jgcc <= jgcc;
end ad;



-- Seed after: 15418567293719016886,5146137579538277371
