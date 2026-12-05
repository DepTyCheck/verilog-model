-- Seed: 2543702892520295846,2367547912866441307

entity qfgwo is
  port (gyxrrd : buffer real; yqsn : linkage integer; ig : inout integer_vector(0 downto 3));
end qfgwo;

architecture mhqkuzy of qfgwo is
  
begin
  -- Single-driven assignments
  gyxrrd <= 16#C.C#;
  ig <= ig;
end mhqkuzy;

entity galb is
  port (gtjuajsmg : in boolean; fibgqgcp : inout integer; arzhm : buffer time);
end galb;

architecture btdwglw of galb is
  signal wgrdox : integer_vector(0 downto 3);
  signal iy : real;
  signal hb : integer_vector(0 downto 3);
  signal j : integer;
  signal il : real;
  signal zusaguutjd : integer_vector(0 downto 3);
  signal jypa : integer;
  signal xrwiregscb : real;
begin
  khnbc : entity work.qfgwo
    port map (gyxrrd => xrwiregscb, yqsn => jypa, ig => zusaguutjd);
  jivlmljs : entity work.qfgwo
    port map (gyxrrd => il, yqsn => j, ig => hb);
  bwvwnhwh : entity work.qfgwo
    port map (gyxrrd => iy, yqsn => fibgqgcp, ig => wgrdox);
end btdwglw;

library ieee;
use ieee.std_logic_1164.all;

entity imwntic is
  port (vk : in boolean_vector(4 downto 4); e : inout integer; vyvfzu : buffer std_logic_vector(1 downto 0));
end imwntic;

architecture jwkwzbhlzw of imwntic is
  signal ccy : integer_vector(0 downto 3);
  signal wgaanvwfi : integer;
  signal snsthf : real;
  signal kguxfdfay : time;
  signal sxsr : integer;
  signal mmbr : boolean;
begin
  agtnsujxp : entity work.galb
    port map (gtjuajsmg => mmbr, fibgqgcp => sxsr, arzhm => kguxfdfay);
  gb : entity work.qfgwo
    port map (gyxrrd => snsthf, yqsn => wgaanvwfi, ig => ccy);
  
  -- Single-driven assignments
  e <= 8#1#;
  mmbr <= mmbr;
  
  -- Multi-driven assignments
  vyvfzu <= ('0', 'Z');
  vyvfzu <= vyvfzu;
  vyvfzu <= "H-";
end jwkwzbhlzw;



-- Seed after: 10902823535845667286,2367547912866441307
