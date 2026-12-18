-- Seed: 8348211340787597935,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity buoygyaz is
  port (jbg : in time; v : in std_logic_vector(0 to 4); cxnfh : inout time);
end buoygyaz;

architecture qcvquhlv of buoygyaz is
  
begin
  -- Single-driven assignments
  cxnfh <= cxnfh;
end qcvquhlv;

entity ppkdbn is
  port (ed : out real);
end ppkdbn;

library ieee;
use ieee.std_logic_1164.all;

architecture fimgwmgi of ppkdbn is
  signal fkyrbzcn : time;
  signal tog : time;
  signal vbpr : time;
  signal r : std_logic_vector(0 to 4);
  signal ovgmet : time;
begin
  q : entity work.buoygyaz
    port map (jbg => ovgmet, v => r, cxnfh => ovgmet);
  ystnu : entity work.buoygyaz
    port map (jbg => vbpr, v => r, cxnfh => vbpr);
  oysjhnqf : entity work.buoygyaz
    port map (jbg => ovgmet, v => r, cxnfh => tog);
  dpojyo : entity work.buoygyaz
    port map (jbg => fkyrbzcn, v => r, cxnfh => fkyrbzcn);
  
  -- Single-driven assignments
  ed <= ed;
  
  -- Multi-driven assignments
  r <= ('X', 'L', 'X', 'H', 'H');
  r <= "LX-HL";
  r <= r;
end fimgwmgi;



-- Seed after: 9043658488628339145,11247572906553390835
