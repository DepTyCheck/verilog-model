-- Seed: 2118832356461224480,11247572906553390835

entity kaxgrxnka is
  port (wyar : out real);
end kaxgrxnka;

architecture kespsbwbqi of kaxgrxnka is
  
begin
  -- Single-driven assignments
  wyar <= 2.4_2_1;
end kespsbwbqi;

entity qn is
  port (yqnsm : in time; jpaxc : linkage time; xgiiggu : linkage real; k : inout real);
end qn;

architecture kpdfsoj of qn is
  signal tuoijjybsq : real;
begin
  qtyrynm : entity work.kaxgrxnka
    port map (wyar => tuoijjybsq);
  xbg : entity work.kaxgrxnka
    port map (wyar => k);
end kpdfsoj;

library ieee;
use ieee.std_logic_1164.all;

entity wbpln is
  port (elwrvmtry : out real_vector(1 to 3); hbw : out std_logic; xvzqlrta : buffer std_logic_vector(0 to 3));
end wbpln;

architecture myhs of wbpln is
  signal zpit : real;
  signal o : real;
  signal rlzuq : time;
  signal jruos : time;
  signal gbie : real;
begin
  jvlqh : entity work.kaxgrxnka
    port map (wyar => gbie);
  ntwfwmjn : entity work.qn
    port map (yqnsm => jruos, jpaxc => rlzuq, xgiiggu => o, k => zpit);
  
  -- Single-driven assignments
  jruos <= 44311 ns;
  
  -- Multi-driven assignments
  hbw <= hbw;
  hbw <= hbw;
  xvzqlrta <= ('H', 'L', '0', 'H');
  xvzqlrta <= xvzqlrta;
end myhs;



-- Seed after: 11999953318432144017,11247572906553390835
