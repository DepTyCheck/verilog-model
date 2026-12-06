-- Seed: 4557879844287792410,15332573895350793837

entity v is
  port (nhdk : in boolean; ryhr : linkage real);
end v;

architecture tl of v is
  
begin
  
end tl;

library ieee;
use ieee.std_logic_1164.all;

entity ekkjqydqn is
  port (ljfd : in std_logic_vector(4 downto 4); xnqsxhxo : inout real; szueq : buffer real);
end ekkjqydqn;

architecture yioh of ekkjqydqn is
  signal pdwrzezvyx : real;
  signal uqrexiyonf : boolean;
  signal t : real;
  signal oa : boolean;
begin
  acqfqa : entity work.v
    port map (nhdk => oa, ryhr => t);
  vflmd : entity work.v
    port map (nhdk => uqrexiyonf, ryhr => szueq);
  rnnjeoubhi : entity work.v
    port map (nhdk => oa, ryhr => pdwrzezvyx);
  ancojxk : entity work.v
    port map (nhdk => uqrexiyonf, ryhr => xnqsxhxo);
end yioh;

entity olvaul is
  port (gihwv : inout character; cwpqgwd : buffer severity_level);
end olvaul;

library ieee;
use ieee.std_logic_1164.all;

architecture l of olvaul is
  signal sm : real;
  signal dktgn : real;
  signal ggrv : std_logic_vector(4 downto 4);
  signal jedzqnj : real;
  signal q : real;
  signal hbcm : boolean;
begin
  hlvst : entity work.v
    port map (nhdk => hbcm, ryhr => q);
  kltkmz : entity work.v
    port map (nhdk => hbcm, ryhr => jedzqnj);
  cawz : entity work.ekkjqydqn
    port map (ljfd => ggrv, xnqsxhxo => dktgn, szueq => sm);
  
  -- Single-driven assignments
  cwpqgwd <= cwpqgwd;
  hbcm <= TRUE;
  gihwv <= 'f';
  
  -- Multi-driven assignments
  ggrv <= (others => 'U');
  ggrv <= ggrv;
  ggrv <= (others => 'Z');
  ggrv <= (others => '-');
end l;



-- Seed after: 16599574800162845312,15332573895350793837
