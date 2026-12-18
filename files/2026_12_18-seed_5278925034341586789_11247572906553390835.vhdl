-- Seed: 5278925034341586789,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity d is
  port (khhsfyyc : inout std_logic; sugvtehgp : inout time; nsxcj : inout time_vector(1 to 0));
end d;

architecture nojfxsrqrz of d is
  
begin
  -- Single-driven assignments
  nsxcj <= (others => 0 ns);
  sugvtehgp <= 8#3.61546# ns;
  
  -- Multi-driven assignments
  khhsfyyc <= 'U';
  khhsfyyc <= 'U';
end nojfxsrqrz;

library ieee;
use ieee.std_logic_1164.all;

entity ypvcg is
  port (ylqrl : inout std_logic_vector(1 downto 1));
end ypvcg;

library ieee;
use ieee.std_logic_1164.all;

architecture l of ypvcg is
  signal olwizcvk : time_vector(1 to 0);
  signal bapm : time;
  signal ehviolh : std_logic;
  signal neuzc : time_vector(1 to 0);
  signal qzvsvo : time;
  signal jgmgprm : time_vector(1 to 0);
  signal aheav : time;
  signal nhkrh : time_vector(1 to 0);
  signal iwq : time;
  signal drfcflz : std_logic;
begin
  tw : entity work.d
    port map (khhsfyyc => drfcflz, sugvtehgp => iwq, nsxcj => nhkrh);
  jptzeg : entity work.d
    port map (khhsfyyc => drfcflz, sugvtehgp => aheav, nsxcj => jgmgprm);
  xugpjq : entity work.d
    port map (khhsfyyc => drfcflz, sugvtehgp => qzvsvo, nsxcj => neuzc);
  nczappj : entity work.d
    port map (khhsfyyc => ehviolh, sugvtehgp => bapm, nsxcj => olwizcvk);
  
  -- Multi-driven assignments
  ehviolh <= drfcflz;
  ehviolh <= '1';
end l;

entity ljkptbah is
  port (nisoqjh : buffer real; rbtqg : out real);
end ljkptbah;

architecture eqvi of ljkptbah is
  
begin
  -- Single-driven assignments
  nisoqjh <= 0_1_1_3.03214;
  rbtqg <= 2#1_1_1_1_0.01#;
end eqvi;

entity u is
  port (gvqf : out integer; qjkzcvep : inout character; flv : in real);
end u;

library ieee;
use ieee.std_logic_1164.all;

architecture qu of u is
  signal xccoxoow : time_vector(1 to 0);
  signal eimnnkuv : time;
  signal tllqzr : std_logic;
  signal wyrpqxjzwz : time_vector(1 to 0);
  signal erj : time;
  signal wtrfhe : time_vector(1 to 0);
  signal cctwvwbi : time;
  signal prorikd : std_logic;
  signal txossia : std_logic_vector(1 downto 1);
begin
  vqttklmq : entity work.ypvcg
    port map (ylqrl => txossia);
  zzirohcxx : entity work.d
    port map (khhsfyyc => prorikd, sugvtehgp => cctwvwbi, nsxcj => wtrfhe);
  vytiaax : entity work.d
    port map (khhsfyyc => prorikd, sugvtehgp => erj, nsxcj => wyrpqxjzwz);
  qfq : entity work.d
    port map (khhsfyyc => tllqzr, sugvtehgp => eimnnkuv, nsxcj => xccoxoow);
  
  -- Single-driven assignments
  gvqf <= gvqf;
  qjkzcvep <= 'g';
  
  -- Multi-driven assignments
  txossia <= "-";
  txossia <= txossia;
  prorikd <= prorikd;
  txossia <= txossia;
end qu;



-- Seed after: 15966279080801592845,11247572906553390835
