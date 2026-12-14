-- Seed: 113006937744634110,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity hmkgk is
  port (vlkdguxz : in real_vector(1 downto 3); qoa : out integer; cdj : inout integer; i : in std_logic);
end hmkgk;

architecture iz of hmkgk is
  
begin
  -- Single-driven assignments
  cdj <= qoa;
  qoa <= 0_0;
end iz;

library ieee;
use ieee.std_logic_1164.all;

entity kzmj is
  port (hfe : buffer std_logic; peldvmboz : inout std_logic; xhak : inout bit; jffmxbpgfe : out time);
end kzmj;

library ieee;
use ieee.std_logic_1164.all;

architecture nd of kzmj is
  signal ask : std_logic;
  signal jkahkay : integer;
  signal byjwxrlms : integer;
  signal rpktsjm : real_vector(1 downto 3);
  signal qsthj : integer;
  signal awx : integer;
  signal yirhtibwl : real_vector(1 downto 3);
  signal oplswqtqxf : std_logic;
  signal sctluvqdfn : integer;
  signal ozokwyajbg : integer;
  signal rywcdl : real_vector(1 downto 3);
begin
  skddjcr : entity work.hmkgk
    port map (vlkdguxz => rywcdl, qoa => ozokwyajbg, cdj => sctluvqdfn, i => oplswqtqxf);
  mgctrxb : entity work.hmkgk
    port map (vlkdguxz => yirhtibwl, qoa => awx, cdj => qsthj, i => oplswqtqxf);
  n : entity work.hmkgk
    port map (vlkdguxz => rpktsjm, qoa => byjwxrlms, cdj => jkahkay, i => ask);
  
  -- Multi-driven assignments
  peldvmboz <= '1';
  peldvmboz <= oplswqtqxf;
  peldvmboz <= '1';
  peldvmboz <= peldvmboz;
end nd;

entity gwzxlrrz is
  port (ffhmtuknql : out time; qw : buffer integer; q : in severity_level);
end gwzxlrrz;

library ieee;
use ieee.std_logic_1164.all;

architecture ozox of gwzxlrrz is
  signal ok : bit;
  signal oonetmhkik : time;
  signal xn : bit;
  signal ktbh : std_logic;
  signal b : integer;
  signal y : real_vector(1 downto 3);
begin
  berfmtqnyx : entity work.hmkgk
    port map (vlkdguxz => y, qoa => b, cdj => qw, i => ktbh);
  nmqiu : entity work.kzmj
    port map (hfe => ktbh, peldvmboz => ktbh, xhak => xn, jffmxbpgfe => oonetmhkik);
  fcxa : entity work.kzmj
    port map (hfe => ktbh, peldvmboz => ktbh, xhak => ok, jffmxbpgfe => ffhmtuknql);
  
  -- Single-driven assignments
  y <= (others => 0.0);
  
  -- Multi-driven assignments
  ktbh <= ktbh;
  ktbh <= ktbh;
end ozox;

library ieee;
use ieee.std_logic_1164.all;

entity owtiwrbqem is
  port (qcasbet : inout string(1 to 3); yswlezu : inout integer; dsmp : inout std_logic_vector(0 downto 0); xhnguheqd : buffer integer);
end owtiwrbqem;

library ieee;
use ieee.std_logic_1164.all;

architecture togfzsbrb of owtiwrbqem is
  signal vtgvajv : std_logic;
  signal agv : integer;
  signal hlwx : real_vector(1 downto 3);
begin
  advhty : entity work.hmkgk
    port map (vlkdguxz => hlwx, qoa => agv, cdj => xhnguheqd, i => vtgvajv);
  
  -- Multi-driven assignments
  dsmp <= (others => '1');
  dsmp <= "Z";
end togfzsbrb;



-- Seed after: 14293957568580269985,6550258720498920545
