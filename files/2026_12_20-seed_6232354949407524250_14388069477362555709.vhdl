-- Seed: 6232354949407524250,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity agyjjkgxv is
  port (rscc : buffer std_logic; xa : buffer std_logic; hizn : linkage integer_vector(0 downto 2); v : inout integer);
end agyjjkgxv;

architecture ryfs of agyjjkgxv is
  
begin
  -- Single-driven assignments
  v <= v;
  
  -- Multi-driven assignments
  xa <= '1';
  xa <= xa;
  xa <= 'H';
end ryfs;

entity ftkcsyz is
  port (rkqofzqo : out time; kmeh : buffer integer);
end ftkcsyz;

library ieee;
use ieee.std_logic_1164.all;

architecture q of ftkcsyz is
  signal tah : integer_vector(0 downto 2);
  signal d : integer;
  signal ywqxk : integer_vector(0 downto 2);
  signal ddtqpcwwlj : std_logic;
  signal chrb : std_logic;
begin
  hkm : entity work.agyjjkgxv
    port map (rscc => chrb, xa => ddtqpcwwlj, hizn => ywqxk, v => d);
  gtl : entity work.agyjjkgxv
    port map (rscc => chrb, xa => chrb, hizn => tah, v => kmeh);
  
  -- Single-driven assignments
  rkqofzqo <= 2_3 us;
  
  -- Multi-driven assignments
  chrb <= ddtqpcwwlj;
  ddtqpcwwlj <= chrb;
  chrb <= chrb;
  ddtqpcwwlj <= ddtqpcwwlj;
end q;

library ieee;
use ieee.std_logic_1164.all;

entity lmi is
  port (cxlaowmedf : buffer std_logic);
end lmi;

library ieee;
use ieee.std_logic_1164.all;

architecture csrzuj of lmi is
  signal mic : integer;
  signal tghv : time;
  signal sasz : integer;
  signal ieh : integer_vector(0 downto 2);
  signal dk : std_logic;
  signal ikpp : integer;
  signal zhdunkgn : integer_vector(0 downto 2);
  signal o : std_logic;
begin
  k : entity work.agyjjkgxv
    port map (rscc => cxlaowmedf, xa => o, hizn => zhdunkgn, v => ikpp);
  t : entity work.agyjjkgxv
    port map (rscc => cxlaowmedf, xa => dk, hizn => ieh, v => sasz);
  gtlhoadw : entity work.ftkcsyz
    port map (rkqofzqo => tghv, kmeh => mic);
  
  -- Multi-driven assignments
  cxlaowmedf <= '0';
  dk <= cxlaowmedf;
end csrzuj;



-- Seed after: 3671959092048212056,14388069477362555709
