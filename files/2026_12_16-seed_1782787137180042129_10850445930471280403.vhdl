-- Seed: 1782787137180042129,10850445930471280403

entity qco is
  port (onc : in severity_level; yaf : buffer time);
end qco;

architecture rvaegtx of qco is
  
begin
  
end rvaegtx;

library ieee;
use ieee.std_logic_1164.all;

entity ironphyt is
  port (swvlipzns : out bit; icdchfd : inout std_logic);
end ironphyt;

architecture fizzu of ironphyt is
  signal h : time;
  signal nnwzcsxo : severity_level;
  signal wic : time;
  signal kn : time;
  signal qtc : time;
  signal rsoxx : severity_level;
begin
  scvjl : entity work.qco
    port map (onc => rsoxx, yaf => qtc);
  bnwvkcoix : entity work.qco
    port map (onc => rsoxx, yaf => kn);
  g : entity work.qco
    port map (onc => rsoxx, yaf => wic);
  cqpktjsx : entity work.qco
    port map (onc => nnwzcsxo, yaf => h);
  
  -- Single-driven assignments
  swvlipzns <= '0';
  rsoxx <= ERROR;
  nnwzcsxo <= FAILURE;
  
  -- Multi-driven assignments
  icdchfd <= icdchfd;
end fizzu;



-- Seed after: 8169726702676977178,10850445930471280403
