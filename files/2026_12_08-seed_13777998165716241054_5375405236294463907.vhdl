-- Seed: 13777998165716241054,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (jrmgicrdk : inout std_logic_vector(3 downto 2); tepqey : in std_logic);
end s;

architecture bsfdz of s is
  
begin
  -- Multi-driven assignments
  jrmgicrdk <= "1Z";
  jrmgicrdk <= ('H', 'X');
  jrmgicrdk <= jrmgicrdk;
  jrmgicrdk <= jrmgicrdk;
end bsfdz;

entity vqobofp is
  port (jmlayqaf : buffer time_vector(3 downto 4); oegypx : linkage time_vector(1 to 4); arqkvyiy : buffer boolean);
end vqobofp;

library ieee;
use ieee.std_logic_1164.all;

architecture vwnenl of vqobofp is
  signal wqvvpiz : std_logic_vector(3 downto 2);
  signal pvjav : std_logic;
  signal r : std_logic_vector(3 downto 2);
begin
  ucucoqc : entity work.s
    port map (jrmgicrdk => r, tepqey => pvjav);
  pqnqdxxw : entity work.s
    port map (jrmgicrdk => wqvvpiz, tepqey => pvjav);
  jpfh : entity work.s
    port map (jrmgicrdk => r, tepqey => pvjav);
  
  -- Single-driven assignments
  arqkvyiy <= arqkvyiy;
  jmlayqaf <= (others => 0 ns);
end vwnenl;

library ieee;
use ieee.std_logic_1164.all;

entity nkhm is
  port (jbdvtat : in string(3 downto 3); oxw : linkage std_logic_vector(1 downto 3); eozitoxu : in real);
end nkhm;

library ieee;
use ieee.std_logic_1164.all;

architecture c of nkhm is
  signal wor : std_logic_vector(3 downto 2);
  signal wg : std_logic;
  signal tbjuxksdgb : std_logic_vector(3 downto 2);
  signal oeaj : std_logic;
  signal rg : std_logic_vector(3 downto 2);
begin
  fdcgxg : entity work.s
    port map (jrmgicrdk => rg, tepqey => oeaj);
  xhxiaohv : entity work.s
    port map (jrmgicrdk => tbjuxksdgb, tepqey => wg);
  yhv : entity work.s
    port map (jrmgicrdk => wor, tepqey => oeaj);
  
  -- Multi-driven assignments
  wg <= oeaj;
  rg <= wor;
  tbjuxksdgb <= "UX";
  rg <= ('X', 'U');
end c;

library ieee;
use ieee.std_logic_1164.all;

entity gzayiysfc is
  port (pkkqlxqakq : linkage std_logic_vector(0 to 0); lokewje : buffer time; oaoxekvit : linkage time; kfaqvpvslb : linkage std_logic_vector(0 to 0));
end gzayiysfc;

library ieee;
use ieee.std_logic_1164.all;

architecture flteqp of gzayiysfc is
  signal edkwovolhd : std_logic_vector(3 downto 2);
  signal mdwjynyt : std_logic_vector(3 downto 2);
  signal wberlfer : real;
  signal dil : std_logic_vector(1 downto 3);
  signal ehop : string(3 downto 3);
  signal puwdbu : std_logic;
  signal faymhy : std_logic_vector(3 downto 2);
begin
  kqbbe : entity work.s
    port map (jrmgicrdk => faymhy, tepqey => puwdbu);
  chslsuycs : entity work.nkhm
    port map (jbdvtat => ehop, oxw => dil, eozitoxu => wberlfer);
  gvwt : entity work.s
    port map (jrmgicrdk => mdwjynyt, tepqey => puwdbu);
  wge : entity work.s
    port map (jrmgicrdk => edkwovolhd, tepqey => puwdbu);
  
  -- Single-driven assignments
  lokewje <= lokewje;
  wberlfer <= 2#01.10#;
  ehop <= (others => 'd');
  
  -- Multi-driven assignments
  edkwovolhd <= faymhy;
  edkwovolhd <= edkwovolhd;
  faymhy <= faymhy;
end flteqp;



-- Seed after: 12754947559993290031,5375405236294463907
