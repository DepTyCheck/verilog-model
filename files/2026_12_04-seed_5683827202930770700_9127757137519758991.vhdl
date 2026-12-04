-- Seed: 5683827202930770700,9127757137519758991

entity ewssvcw is
  port (annr : in bit_vector(1 to 3));
end ewssvcw;

architecture l of ewssvcw is
  
begin
  
end l;

library ieee;
use ieee.std_logic_1164.all;

entity ebl is
  port (sjc : linkage time; xhshl : out integer; vsdsbxjg : buffer bit; tjijra : linkage std_logic_vector(2 to 3));
end ebl;

architecture nugqoap of ebl is
  signal dfrxbd : bit_vector(1 to 3);
  signal vvozaqjkb : bit_vector(1 to 3);
begin
  llhwug : entity work.ewssvcw
    port map (annr => vvozaqjkb);
  hbi : entity work.ewssvcw
    port map (annr => dfrxbd);
  nnt : entity work.ewssvcw
    port map (annr => vvozaqjkb);
  pq : entity work.ewssvcw
    port map (annr => vvozaqjkb);
  
  -- Single-driven assignments
  vsdsbxjg <= vsdsbxjg;
  xhshl <= 2#11#;
end nugqoap;



-- Seed after: 13744531379921256481,9127757137519758991
