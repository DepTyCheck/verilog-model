-- Seed: 1048167549015614305,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity kvvnsu is
  port (u : linkage boolean; qhnud : linkage std_logic_vector(1 downto 1); wu : in time_vector(2 downto 1));
end kvvnsu;

architecture vfnyu of kvvnsu is
  
begin
  
end vfnyu;

library ieee;
use ieee.std_logic_1164.all;

entity xdbkufywt is
  port (ffq : inout std_logic; nnczyk : buffer std_logic_vector(0 downto 1));
end xdbkufywt;

architecture bj of xdbkufywt is
  
begin
  
end bj;

library ieee;
use ieee.std_logic_1164.all;

entity ruqnqlr is
  port (cpopzbpbgr : buffer std_logic);
end ruqnqlr;

library ieee;
use ieee.std_logic_1164.all;

architecture unbmagk of ruqnqlr is
  signal mpnsc : std_logic_vector(0 downto 1);
  signal arotyg : std_logic_vector(0 downto 1);
  signal kdmbgkoeox : std_logic;
  signal jndwzipd : time_vector(2 downto 1);
  signal tatxrhl : std_logic_vector(1 downto 1);
  signal iltv : boolean;
begin
  jmdqp : entity work.kvvnsu
    port map (u => iltv, qhnud => tatxrhl, wu => jndwzipd);
  k : entity work.xdbkufywt
    port map (ffq => kdmbgkoeox, nnczyk => arotyg);
  ugqujmmv : entity work.xdbkufywt
    port map (ffq => cpopzbpbgr, nnczyk => mpnsc);
end unbmagk;

library ieee;
use ieee.std_logic_1164.all;

entity hesicdqgct is
  port (tiuxwp : in std_logic; zrnxyn : in severity_level);
end hesicdqgct;

library ieee;
use ieee.std_logic_1164.all;

architecture d of hesicdqgct is
  signal tre : std_logic_vector(1 downto 1);
  signal wdylapmily : boolean;
  signal imcopozmm : std_logic;
  signal rj : time_vector(2 downto 1);
  signal mdeapcgvn : std_logic_vector(1 downto 1);
  signal tamqk : boolean;
begin
  iucftlgjk : entity work.kvvnsu
    port map (u => tamqk, qhnud => mdeapcgvn, wu => rj);
  kgputxi : entity work.ruqnqlr
    port map (cpopzbpbgr => imcopozmm);
  vnmb : entity work.kvvnsu
    port map (u => wdylapmily, qhnud => tre, wu => rj);
  
  -- Single-driven assignments
  rj <= (16#F1B7.3# ms, 8#4.0_1_0_5# ms);
  
  -- Multi-driven assignments
  imcopozmm <= 'L';
end d;



-- Seed after: 7617320069597538134,6550258720498920545
