-- Seed: 15307443424796594252,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity wwh is
  port (taolozet : inout std_logic; yu : buffer integer; pgtgn : linkage time_vector(3 to 4); b : buffer time);
end wwh;

architecture gpssxmz of wwh is
  
begin
  -- Single-driven assignments
  b <= 2#1_1_0.0_0# ps;
  yu <= 8#25#;
  
  -- Multi-driven assignments
  taolozet <= taolozet;
  taolozet <= 'L';
end gpssxmz;

entity xbvujrxio is
  port (rronabjazm : out character; upuaz : linkage integer; mdenqmpx : linkage real);
end xbvujrxio;

library ieee;
use ieee.std_logic_1164.all;

architecture kxsl of xbvujrxio is
  signal rptaaoemvx : time;
  signal xso : time_vector(3 to 4);
  signal kbokemn : integer;
  signal hunuvtsg : std_logic;
  signal bukpknc : time;
  signal cgfrk : time_vector(3 to 4);
  signal hmbifqiyp : integer;
  signal csbkadyg : std_logic;
  signal sph : time;
  signal qmjdqvcq : time_vector(3 to 4);
  signal atfubmwetk : integer;
  signal liupbaoz : std_logic;
  signal oqtqnjljd : time;
  signal frh : time_vector(3 to 4);
  signal exfqpte : integer;
  signal elac : std_logic;
begin
  ylilueh : entity work.wwh
    port map (taolozet => elac, yu => exfqpte, pgtgn => frh, b => oqtqnjljd);
  juwccdwisw : entity work.wwh
    port map (taolozet => liupbaoz, yu => atfubmwetk, pgtgn => qmjdqvcq, b => sph);
  h : entity work.wwh
    port map (taolozet => csbkadyg, yu => hmbifqiyp, pgtgn => cgfrk, b => bukpknc);
  mvsawyc : entity work.wwh
    port map (taolozet => hunuvtsg, yu => kbokemn, pgtgn => xso, b => rptaaoemvx);
  
  -- Multi-driven assignments
  hunuvtsg <= elac;
  csbkadyg <= '0';
  elac <= 'U';
  liupbaoz <= liupbaoz;
end kxsl;



-- Seed after: 13174232755620453208,2091696136730620127
