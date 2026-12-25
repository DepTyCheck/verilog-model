-- Seed: 15922916321047516226,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity ot is
  port (krddxk : buffer std_logic; pvjlq : inout integer; poikfe : inout integer);
end ot;

architecture tj of ot is
  
begin
  -- Single-driven assignments
  pvjlq <= poikfe;
  poikfe <= poikfe;
  
  -- Multi-driven assignments
  krddxk <= '1';
  krddxk <= 'W';
  krddxk <= krddxk;
end tj;

entity lw is
  port (iuoeeu : linkage real; tqsjdxpxhr : linkage integer);
end lw;

library ieee;
use ieee.std_logic_1164.all;

architecture rho of lw is
  signal vcmqh : integer;
  signal qmuhwc : integer;
  signal yaddmxzxvn : std_logic;
  signal xnlwit : integer;
  signal wugdxzwt : integer;
  signal psxb : integer;
  signal fibtydkp : integer;
  signal md : std_logic;
begin
  ac : entity work.ot
    port map (krddxk => md, pvjlq => fibtydkp, poikfe => psxb);
  cbej : entity work.ot
    port map (krddxk => md, pvjlq => wugdxzwt, poikfe => xnlwit);
  h : entity work.ot
    port map (krddxk => yaddmxzxvn, pvjlq => qmuhwc, poikfe => vcmqh);
end rho;



-- Seed after: 15974221995029841023,15087613411792430773
