-- Seed: 15396897829799974984,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity xhr is
  port (qjcns : out time_vector(0 downto 3); wuwaaxf : buffer std_logic_vector(4 downto 1));
end xhr;

architecture xr of xhr is
  
begin
  -- Single-driven assignments
  qjcns <= (others => 0 ns);
end xr;

library ieee;
use ieee.std_logic_1164.all;

entity gotlddcig is
  port (mokamk : buffer std_logic_vector(4 to 3); sslgdhyap : in string(4 to 5); mgykwu : buffer time; qgmottws : out severity_level);
end gotlddcig;

library ieee;
use ieee.std_logic_1164.all;

architecture liyvmxwlh of gotlddcig is
  signal lanw : time_vector(0 downto 3);
  signal lisogl : std_logic_vector(4 downto 1);
  signal ptretrmi : time_vector(0 downto 3);
begin
  zpshsz : entity work.xhr
    port map (qjcns => ptretrmi, wuwaaxf => lisogl);
  ubbx : entity work.xhr
    port map (qjcns => lanw, wuwaaxf => lisogl);
  
  -- Multi-driven assignments
  mokamk <= "";
  mokamk <= mokamk;
end liyvmxwlh;

entity yzkc is
  port (alt : buffer time);
end yzkc;

library ieee;
use ieee.std_logic_1164.all;

architecture qbqyulo of yzkc is
  signal mgdpal : severity_level;
  signal j : time;
  signal wesby : std_logic_vector(4 to 3);
  signal l : severity_level;
  signal vhyqgkwc : time;
  signal kvdyunjyb : string(4 to 5);
  signal lxs : std_logic_vector(4 to 3);
  signal hagcxtpgi : time_vector(0 downto 3);
  signal mhvyapha : std_logic_vector(4 downto 1);
  signal bktqch : time_vector(0 downto 3);
begin
  zqkbpoab : entity work.xhr
    port map (qjcns => bktqch, wuwaaxf => mhvyapha);
  ceannzt : entity work.xhr
    port map (qjcns => hagcxtpgi, wuwaaxf => mhvyapha);
  rpaubawjhx : entity work.gotlddcig
    port map (mokamk => lxs, sslgdhyap => kvdyunjyb, mgykwu => vhyqgkwc, qgmottws => l);
  mdtj : entity work.gotlddcig
    port map (mokamk => wesby, sslgdhyap => kvdyunjyb, mgykwu => j, qgmottws => mgdpal);
  
  -- Single-driven assignments
  alt <= 2#0_0_0# fs;
  kvdyunjyb <= ('a', 'y');
  
  -- Multi-driven assignments
  wesby <= "";
  mhvyapha <= mhvyapha;
  mhvyapha <= ('Z', 'X', '0', 'X');
end qbqyulo;



-- Seed after: 9946963739581950296,17111002878717095789
