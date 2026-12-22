-- Seed: 9304560240227988564,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity ksgfvnev is
  port (skpcqqtw : inout string(5 downto 5); koqiqv : inout time; soxjjw : buffer std_logic; vzmnshjxu : buffer time);
end ksgfvnev;

architecture cwbgii of ksgfvnev is
  
begin
  -- Single-driven assignments
  vzmnshjxu <= koqiqv;
  
  -- Multi-driven assignments
  soxjjw <= 'X';
  soxjjw <= 'L';
end cwbgii;

library ieee;
use ieee.std_logic_1164.all;

entity ckrcujlms is
  port (lbvdxxsnb : in severity_level; gnz : buffer std_logic; ralmsqn : buffer time);
end ckrcujlms;

library ieee;
use ieee.std_logic_1164.all;

architecture br of ckrcujlms is
  signal uewypn : time;
  signal vqkhf : string(5 downto 5);
  signal ve : time;
  signal s : std_logic;
  signal wpue : time;
  signal eolkhygkaq : string(5 downto 5);
begin
  bme : entity work.ksgfvnev
    port map (skpcqqtw => eolkhygkaq, koqiqv => wpue, soxjjw => s, vzmnshjxu => ve);
  vxgzdsmvaw : entity work.ksgfvnev
    port map (skpcqqtw => vqkhf, koqiqv => uewypn, soxjjw => gnz, vzmnshjxu => ralmsqn);
end br;

library ieee;
use ieee.std_logic_1164.all;

entity nxjai is
  port (ci : out severity_level; wnxjj : in std_logic);
end nxjai;

library ieee;
use ieee.std_logic_1164.all;

architecture mwwvhej of nxjai is
  signal f : time;
  signal rqh : std_logic;
  signal uc : time;
  signal yj : string(5 downto 5);
  signal axagw : time;
  signal djbahfhsu : std_logic;
  signal pehccww : time;
  signal tsjmfgft : string(5 downto 5);
  signal osve : time;
  signal ezvigdtmmj : std_logic;
  signal czwouy : severity_level;
  signal oqqqwiwno : time;
  signal rle : std_logic;
  signal gvvaotairx : time;
  signal hjnajieyb : string(5 downto 5);
begin
  dei : entity work.ksgfvnev
    port map (skpcqqtw => hjnajieyb, koqiqv => gvvaotairx, soxjjw => rle, vzmnshjxu => oqqqwiwno);
  olibfyc : entity work.ckrcujlms
    port map (lbvdxxsnb => czwouy, gnz => ezvigdtmmj, ralmsqn => osve);
  krbjgl : entity work.ksgfvnev
    port map (skpcqqtw => tsjmfgft, koqiqv => pehccww, soxjjw => djbahfhsu, vzmnshjxu => axagw);
  rjvlu : entity work.ksgfvnev
    port map (skpcqqtw => yj, koqiqv => uc, soxjjw => rqh, vzmnshjxu => f);
  
  -- Single-driven assignments
  czwouy <= ci;
  ci <= ci;
  
  -- Multi-driven assignments
  rle <= '-';
end mwwvhej;



-- Seed after: 3149208560857857693,413211961850910359
