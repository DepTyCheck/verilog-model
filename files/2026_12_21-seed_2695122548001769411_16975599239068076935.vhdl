-- Seed: 2695122548001769411,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity z is
  port (ecq : in std_logic; h : inout bit; edzjk : inout std_logic; kihqcelc : out real);
end z;

architecture gotmvv of z is
  
begin
  
end gotmvv;

entity nwnxcd is
  port (aibikw : in time);
end nwnxcd;

library ieee;
use ieee.std_logic_1164.all;

architecture k of nwnxcd is
  signal lonh : real;
  signal svxft : bit;
  signal bhbicvczjx : real;
  signal tekfdxm : bit;
  signal uhqysirrek : real;
  signal kuoqwj : std_logic;
  signal invibrd : bit;
  signal mtohi : std_logic;
  signal bpmgkhv : real;
  signal tfq : bit;
  signal u : std_logic;
begin
  yb : entity work.z
    port map (ecq => u, h => tfq, edzjk => u, kihqcelc => bpmgkhv);
  zt : entity work.z
    port map (ecq => mtohi, h => invibrd, edzjk => kuoqwj, kihqcelc => uhqysirrek);
  iz : entity work.z
    port map (ecq => kuoqwj, h => tekfdxm, edzjk => u, kihqcelc => bhbicvczjx);
  gmdtoj : entity work.z
    port map (ecq => mtohi, h => svxft, edzjk => u, kihqcelc => lonh);
  
  -- Multi-driven assignments
  kuoqwj <= u;
  u <= '0';
  mtohi <= 'H';
  u <= '-';
end k;



-- Seed after: 2896919540125419192,16975599239068076935
