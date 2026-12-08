-- Seed: 12771872904680424897,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity xjelyoeagd is
  port (kqbmxd : linkage std_logic_vector(4 downto 1));
end xjelyoeagd;

architecture toufglxv of xjelyoeagd is
  
begin
  
end toufglxv;

library ieee;
use ieee.std_logic_1164.all;

entity tmo is
  port ( vvn : inout std_logic_vector(4 to 0)
  ; jczxrlu : inout std_logic_vector(2 downto 1)
  ; tjxastx : linkage boolean
  ; qwebj : inout integer_vector(2 downto 4)
  );
end tmo;

library ieee;
use ieee.std_logic_1164.all;

architecture kzdfxfe of tmo is
  signal tkdeds : std_logic_vector(4 downto 1);
begin
  rflfvc : entity work.xjelyoeagd
    port map (kqbmxd => tkdeds);
  
  -- Single-driven assignments
  qwebj <= (others => 0);
  
  -- Multi-driven assignments
  tkdeds <= tkdeds;
  jczxrlu <= ('-', '-');
end kzdfxfe;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (wgcgf : linkage std_logic);
end g;

architecture ylyjcpht of g is
  
begin
  
end ylyjcpht;

entity egcpky is
  port (joc : buffer real);
end egcpky;

library ieee;
use ieee.std_logic_1164.all;

architecture hzj of egcpky is
  signal ilhvyorfz : integer_vector(2 downto 4);
  signal qkccqi : boolean;
  signal afrvallc : std_logic_vector(4 to 0);
  signal faicjwfz : integer_vector(2 downto 4);
  signal tjmatdtswc : boolean;
  signal c : std_logic_vector(2 downto 1);
  signal tkernl : std_logic_vector(4 to 0);
  signal ax : std_logic_vector(4 downto 1);
begin
  bkvznjnkq : entity work.xjelyoeagd
    port map (kqbmxd => ax);
  t : entity work.xjelyoeagd
    port map (kqbmxd => ax);
  gyz : entity work.tmo
    port map (vvn => tkernl, jczxrlu => c, tjxastx => tjmatdtswc, qwebj => faicjwfz);
  jxbxykxmfw : entity work.tmo
    port map (vvn => afrvallc, jczxrlu => c, tjxastx => qkccqi, qwebj => ilhvyorfz);
  
  -- Single-driven assignments
  joc <= 2#0.1#;
  
  -- Multi-driven assignments
  ax <= ax;
  c <= c;
  ax <= ax;
  afrvallc <= "";
end hzj;



-- Seed after: 408660177417581132,5375405236294463907
