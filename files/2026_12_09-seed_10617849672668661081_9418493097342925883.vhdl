-- Seed: 10617849672668661081,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity qnt is
  port (ye : in time; crxaadqndq : in std_logic; ehanbxk : linkage real);
end qnt;

architecture mznn of qnt is
  
begin
  
end mznn;

library ieee;
use ieee.std_logic_1164.all;

entity arjukm is
  port (ixerwcovd : inout std_logic; aunrvcy : in std_logic_vector(1 to 3); aawemk : in time);
end arjukm;

architecture bxja of arjukm is
  signal vnavjlxpsx : real;
  signal samzlpy : time;
begin
  gannywyj : entity work.qnt
    port map (ye => samzlpy, crxaadqndq => ixerwcovd, ehanbxk => vnavjlxpsx);
  
  -- Single-driven assignments
  samzlpy <= 2#0# ps;
  
  -- Multi-driven assignments
  ixerwcovd <= 'U';
  ixerwcovd <= 'H';
end bxja;

library ieee;
use ieee.std_logic_1164.all;

entity vbhy is
  port (jeezev : inout std_logic_vector(0 to 4); flojmy : buffer std_logic; rufnikcmi : buffer std_logic_vector(1 to 2));
end vbhy;

library ieee;
use ieee.std_logic_1164.all;

architecture taiyxl of vbhy is
  signal ollndf : time;
  signal brkaa : std_logic_vector(1 to 3);
  signal yzkyrjhh : std_logic;
begin
  pwwmiam : entity work.arjukm
    port map (ixerwcovd => yzkyrjhh, aunrvcy => brkaa, aawemk => ollndf);
  
  -- Single-driven assignments
  ollndf <= 1 sec;
  
  -- Multi-driven assignments
  yzkyrjhh <= '0';
  flojmy <= flojmy;
  yzkyrjhh <= 'H';
end taiyxl;

library ieee;
use ieee.std_logic_1164.all;

entity faizvnztdk is
  port (x : inout std_logic; v : buffer std_logic; wtbfjn : inout time);
end faizvnztdk;

library ieee;
use ieee.std_logic_1164.all;

architecture xgkao of faizvnztdk is
  signal ugintore : std_logic_vector(1 to 2);
  signal bdiua : std_logic_vector(0 to 4);
  signal hajsvy : std_logic_vector(1 to 2);
  signal tdtqwztrdj : std_logic_vector(0 to 4);
begin
  iw : entity work.vbhy
    port map (jeezev => tdtqwztrdj, flojmy => x, rufnikcmi => hajsvy);
  snhqsqahjt : entity work.vbhy
    port map (jeezev => bdiua, flojmy => v, rufnikcmi => ugintore);
end xgkao;



-- Seed after: 8774071369774028626,9418493097342925883
