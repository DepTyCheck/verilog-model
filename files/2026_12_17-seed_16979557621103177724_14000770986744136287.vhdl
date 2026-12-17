-- Seed: 16979557621103177724,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity vpgcmjm is
  port (olcvqytbr : buffer std_logic_vector(1 to 2); gkvstc : buffer std_logic; rgwmvxxl : linkage time; twockwia : inout time);
end vpgcmjm;

architecture lcpcxng of vpgcmjm is
  
begin
  -- Single-driven assignments
  twockwia <= 3 sec;
  
  -- Multi-driven assignments
  gkvstc <= 'Z';
  gkvstc <= gkvstc;
  gkvstc <= gkvstc;
  gkvstc <= 'U';
end lcpcxng;

library ieee;
use ieee.std_logic_1164.all;

entity dm is
  port (sob : in std_logic_vector(4 to 4); znwjq : buffer severity_level; uevuqh : out time; zyedibtzvk : linkage real);
end dm;

architecture qdzttkqfle of dm is
  
begin
  -- Single-driven assignments
  uevuqh <= uevuqh;
  znwjq <= znwjq;
end qdzttkqfle;

library ieee;
use ieee.std_logic_1164.all;

entity imuzokgi is
  port (vkfdaoybap : buffer std_logic_vector(0 to 3); cfdefzxlx : buffer std_logic_vector(3 downto 1); xq : linkage severity_level);
end imuzokgi;

library ieee;
use ieee.std_logic_1164.all;

architecture co of imuzokgi is
  signal dmlgsoq : real;
  signal qjq : time;
  signal liuttlu : severity_level;
  signal sxyvluwsif : std_logic_vector(4 to 4);
  signal uxkfbbmv : time;
  signal sbdbnnxzv : time;
  signal iiitp : std_logic;
  signal igpi : std_logic_vector(1 to 2);
begin
  tahszrnub : entity work.vpgcmjm
    port map (olcvqytbr => igpi, gkvstc => iiitp, rgwmvxxl => sbdbnnxzv, twockwia => uxkfbbmv);
  yc : entity work.dm
    port map (sob => sxyvluwsif, znwjq => liuttlu, uevuqh => qjq, zyedibtzvk => dmlgsoq);
  
  -- Multi-driven assignments
  igpi <= "01";
  cfdefzxlx <= ('L', 'Z', '0');
  cfdefzxlx <= ('Z', 'W', '-');
end co;



-- Seed after: 14145231796196798234,14000770986744136287
