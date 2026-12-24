-- Seed: 18133828691780450914,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity jcwifst is
  port (vwe : in severity_level; rmmbgnaw : buffer std_logic_vector(0 downto 2); aiyvkyho : buffer integer; fqzv : buffer std_logic);
end jcwifst;

architecture gla of jcwifst is
  
begin
  -- Single-driven assignments
  aiyvkyho <= aiyvkyho;
  
  -- Multi-driven assignments
  fqzv <= fqzv;
end gla;

entity vo is
  port (swe : in bit);
end vo;

library ieee;
use ieee.std_logic_1164.all;

architecture a of vo is
  signal oih : integer;
  signal aqivmcn : std_logic_vector(0 downto 2);
  signal sglseo : severity_level;
  signal juigkv : std_logic;
  signal vwn : integer;
  signal huxir : std_logic_vector(0 downto 2);
  signal dhdpma : integer;
  signal vlfi : std_logic;
  signal jcf : integer;
  signal v : std_logic_vector(0 downto 2);
  signal uckcef : severity_level;
begin
  buqldlt : entity work.jcwifst
    port map (vwe => uckcef, rmmbgnaw => v, aiyvkyho => jcf, fqzv => vlfi);
  zidtaawi : entity work.jcwifst
    port map (vwe => uckcef, rmmbgnaw => v, aiyvkyho => dhdpma, fqzv => vlfi);
  amxcpusn : entity work.jcwifst
    port map (vwe => uckcef, rmmbgnaw => huxir, aiyvkyho => vwn, fqzv => juigkv);
  pkbobhngqs : entity work.jcwifst
    port map (vwe => sglseo, rmmbgnaw => aqivmcn, aiyvkyho => oih, fqzv => juigkv);
  
  -- Single-driven assignments
  sglseo <= uckcef;
end a;

library ieee;
use ieee.std_logic_1164.all;

entity jibn is
  port (muk : inout std_logic);
end jibn;

library ieee;
use ieee.std_logic_1164.all;

architecture kjky of jibn is
  signal ekvoobyg : integer;
  signal uanbn : std_logic;
  signal enm : integer;
  signal lyhlvtbu : std_logic_vector(0 downto 2);
  signal rmjxfzpufj : severity_level;
begin
  arkg : entity work.jcwifst
    port map (vwe => rmjxfzpufj, rmmbgnaw => lyhlvtbu, aiyvkyho => enm, fqzv => uanbn);
  poxrdkybqs : entity work.jcwifst
    port map (vwe => rmjxfzpufj, rmmbgnaw => lyhlvtbu, aiyvkyho => ekvoobyg, fqzv => uanbn);
  
  -- Single-driven assignments
  rmjxfzpufj <= rmjxfzpufj;
  
  -- Multi-driven assignments
  uanbn <= 'Z';
end kjky;

library ieee;
use ieee.std_logic_1164.all;

entity zomncirkhr is
  port (pjrft : in time; ehbmejx : out std_logic; hebuomwt : buffer time; wszhjsdd : buffer std_logic);
end zomncirkhr;

library ieee;
use ieee.std_logic_1164.all;

architecture ks of zomncirkhr is
  signal wwktcic : integer;
  signal ehf : std_logic_vector(0 downto 2);
  signal gqgqcfqu : severity_level;
  signal piwskh : integer;
  signal cvserb : severity_level;
  signal mzsivqxl : std_logic;
  signal nwyez : integer;
  signal rqr : std_logic_vector(0 downto 2);
  signal doamblgcx : severity_level;
  signal ziygqqyes : std_logic;
begin
  hvdw : entity work.jibn
    port map (muk => ziygqqyes);
  pl : entity work.jcwifst
    port map (vwe => doamblgcx, rmmbgnaw => rqr, aiyvkyho => nwyez, fqzv => mzsivqxl);
  tujbaqfc : entity work.jcwifst
    port map (vwe => cvserb, rmmbgnaw => rqr, aiyvkyho => piwskh, fqzv => wszhjsdd);
  hc : entity work.jcwifst
    port map (vwe => gqgqcfqu, rmmbgnaw => ehf, aiyvkyho => wwktcic, fqzv => wszhjsdd);
  
  -- Single-driven assignments
  cvserb <= WARNING;
  hebuomwt <= 8#666# ms;
  gqgqcfqu <= doamblgcx;
  
  -- Multi-driven assignments
  wszhjsdd <= 'X';
end ks;



-- Seed after: 3263825215076706226,2091696136730620127
