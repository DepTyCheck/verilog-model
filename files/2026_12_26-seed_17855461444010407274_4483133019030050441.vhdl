-- Seed: 17855461444010407274,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity qansix is
  port (afcebjyb : inout std_logic);
end qansix;

architecture puoorqvy of qansix is
  
begin
  -- Multi-driven assignments
  afcebjyb <= afcebjyb;
  afcebjyb <= afcebjyb;
  afcebjyb <= 'Z';
  afcebjyb <= afcebjyb;
end puoorqvy;

entity lxu is
  port (iitqhwhxyz : in integer_vector(0 to 4));
end lxu;

library ieee;
use ieee.std_logic_1164.all;

architecture oal of lxu is
  signal iagxf : std_logic;
  signal uxmhzgqlco : std_logic;
begin
  ucigxsw : entity work.qansix
    port map (afcebjyb => uxmhzgqlco);
  pvfiifwy : entity work.qansix
    port map (afcebjyb => iagxf);
  uqqlkjpl : entity work.qansix
    port map (afcebjyb => iagxf);
  
  -- Multi-driven assignments
  iagxf <= uxmhzgqlco;
  iagxf <= uxmhzgqlco;
  uxmhzgqlco <= '1';
end oal;

library ieee;
use ieee.std_logic_1164.all;

entity uyu is
  port ( dq : in time
  ; cvlh : buffer std_logic_vector(0 to 2)
  ; ssuoylyu : buffer std_logic_vector(4 downto 3)
  ; wpkoqhgmag : inout std_logic_vector(4 to 1)
  );
end uyu;

library ieee;
use ieee.std_logic_1164.all;

architecture sjhr of uyu is
  signal c : integer_vector(0 to 4);
  signal unelfkndye : std_logic;
begin
  rkqoimsahk : entity work.qansix
    port map (afcebjyb => unelfkndye);
  zglersvjmf : entity work.lxu
    port map (iitqhwhxyz => c);
  udtymcniat : entity work.qansix
    port map (afcebjyb => unelfkndye);
  
  -- Single-driven assignments
  c <= (2_0_1_2_4, 8#7_7#, 2#1_0_1#, 8#3650#, 11);
  
  -- Multi-driven assignments
  wpkoqhgmag <= wpkoqhgmag;
end sjhr;

entity ugfeggr is
  port (y : linkage time; iiy : inout time; ju : buffer time; cetn : buffer boolean);
end ugfeggr;

library ieee;
use ieee.std_logic_1164.all;

architecture wc of ugfeggr is
  signal uqcenhsdls : integer_vector(0 to 4);
  signal xxjrtlic : std_logic_vector(4 to 1);
  signal mqps : std_logic_vector(4 downto 3);
  signal xjxvntamse : std_logic_vector(0 to 2);
  signal vqlav : time;
  signal nrqn : integer_vector(0 to 4);
  signal cnjf : std_logic;
begin
  cws : entity work.qansix
    port map (afcebjyb => cnjf);
  mzxs : entity work.lxu
    port map (iitqhwhxyz => nrqn);
  ekvdxgul : entity work.uyu
    port map (dq => vqlav, cvlh => xjxvntamse, ssuoylyu => mqps, wpkoqhgmag => xxjrtlic);
  djwiegqyu : entity work.lxu
    port map (iitqhwhxyz => uqcenhsdls);
  
  -- Single-driven assignments
  vqlav <= 340.210 ps;
  uqcenhsdls <= (2#0#, 0_4_2, 16#5#, 2#1101#, 2#00#);
  nrqn <= nrqn;
  ju <= 10 ns;
  cetn <= TRUE;
end wc;



-- Seed after: 927226895592960561,4483133019030050441
