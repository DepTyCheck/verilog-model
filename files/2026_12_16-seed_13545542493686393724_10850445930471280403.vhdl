-- Seed: 13545542493686393724,10850445930471280403

entity ecbbipz is
  port (qrkxxqtoc : inout time; mpcidbewxy : buffer integer);
end ecbbipz;

architecture csu of ecbbipz is
  
begin
  -- Single-driven assignments
  qrkxxqtoc <= 16#A_A.94F# fs;
end csu;

library ieee;
use ieee.std_logic_1164.all;

entity oljyjzmyd is
  port (pgb : linkage std_logic; isafxun : in time_vector(1 downto 2));
end oljyjzmyd;

architecture ylficb of oljyjzmyd is
  signal hltn : integer;
  signal ko : time;
  signal qvtvn : integer;
  signal nkmwx : time;
  signal rhvi : integer;
  signal xmreyitq : time;
  signal bftfsmm : integer;
  signal ebdw : time;
begin
  ui : entity work.ecbbipz
    port map (qrkxxqtoc => ebdw, mpcidbewxy => bftfsmm);
  qsv : entity work.ecbbipz
    port map (qrkxxqtoc => xmreyitq, mpcidbewxy => rhvi);
  o : entity work.ecbbipz
    port map (qrkxxqtoc => nkmwx, mpcidbewxy => qvtvn);
  smrrz : entity work.ecbbipz
    port map (qrkxxqtoc => ko, mpcidbewxy => hltn);
end ylficb;

library ieee;
use ieee.std_logic_1164.all;

entity wbvgjqbu is
  port (tcxje : in std_logic_vector(1 downto 2); uk : out time);
end wbvgjqbu;

library ieee;
use ieee.std_logic_1164.all;

architecture ocds of wbvgjqbu is
  signal tgtectms : integer;
  signal pkpbvu : integer;
  signal mihsxb : time;
  signal uwlorc : time_vector(1 downto 2);
  signal ggbeqsexgp : std_logic;
begin
  gyair : entity work.oljyjzmyd
    port map (pgb => ggbeqsexgp, isafxun => uwlorc);
  ubopmnj : entity work.ecbbipz
    port map (qrkxxqtoc => mihsxb, mpcidbewxy => pkpbvu);
  hnst : entity work.ecbbipz
    port map (qrkxxqtoc => uk, mpcidbewxy => tgtectms);
  
  -- Single-driven assignments
  uwlorc <= uwlorc;
  
  -- Multi-driven assignments
  ggbeqsexgp <= ggbeqsexgp;
  ggbeqsexgp <= '-';
  ggbeqsexgp <= 'U';
end ocds;



-- Seed after: 17326051951513682354,10850445930471280403
