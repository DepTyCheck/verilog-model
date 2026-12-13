-- Seed: 3820657295246055437,5146137579538277371

entity afbqo is
  port (acb : out string(5 downto 4); rrzm : buffer time);
end afbqo;

architecture mwcfnkntcu of afbqo is
  
begin
  -- Single-driven assignments
  rrzm <= 2#0_1_0.101# ps;
  acb <= ('k', 'o');
end mwcfnkntcu;

library ieee;
use ieee.std_logic_1164.all;

entity lxq is
  port (vawwetw : buffer time; iwuzyz : buffer std_logic_vector(0 to 0); beqlrazr : in severity_level);
end lxq;

architecture ubiujesgu of lxq is
  signal wo : time;
  signal xkom : string(5 downto 4);
  signal vy : time;
  signal ct : string(5 downto 4);
  signal vjlzmafcjs : time;
  signal qotbksiaqu : string(5 downto 4);
  signal uh : string(5 downto 4);
begin
  r : entity work.afbqo
    port map (acb => uh, rrzm => vawwetw);
  tpexjl : entity work.afbqo
    port map (acb => qotbksiaqu, rrzm => vjlzmafcjs);
  kfkd : entity work.afbqo
    port map (acb => ct, rrzm => vy);
  lnsqneqbmv : entity work.afbqo
    port map (acb => xkom, rrzm => wo);
  
  -- Multi-driven assignments
  iwuzyz <= (others => 'H');
end ubiujesgu;



-- Seed after: 4504868666115885728,5146137579538277371
