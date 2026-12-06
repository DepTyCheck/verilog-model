-- Seed: 12696344701032346642,15332573895350793837

entity kdw is
  port (sfudswkp : linkage boolean_vector(0 to 0); surqmwjf : inout integer_vector(3 to 2); o : linkage integer; zkkdtwzqz : buffer string(2 downto 5));
end kdw;

architecture mobqqwushi of kdw is
  
begin
  -- Single-driven assignments
  zkkdtwzqz <= (others => ' ');
  surqmwjf <= (others => 0);
end mobqqwushi;

library ieee;
use ieee.std_logic_1164.all;

entity ohxc is
  port ( tk : linkage integer
  ; l : buffer integer_vector(0 downto 1)
  ; bfeyfswp : buffer std_logic_vector(3 downto 0)
  ; tfrswb : in integer_vector(1 downto 0)
  );
end ohxc;

architecture qhdfuqowwh of ohxc is
  signal jgjppmfn : string(2 downto 5);
  signal pqup : integer;
  signal elwdyh : integer_vector(3 to 2);
  signal m : boolean_vector(0 to 0);
  signal vdgro : string(2 downto 5);
  signal vtzmda : boolean_vector(0 to 0);
  signal gbakqwurfv : string(2 downto 5);
  signal jcnzjuzqte : integer;
  signal graj : integer_vector(3 to 2);
  signal zgk : boolean_vector(0 to 0);
begin
  ysk : entity work.kdw
    port map (sfudswkp => zgk, surqmwjf => graj, o => jcnzjuzqte, zkkdtwzqz => gbakqwurfv);
  mglnslew : entity work.kdw
    port map (sfudswkp => vtzmda, surqmwjf => l, o => tk, zkkdtwzqz => vdgro);
  bxomkuyv : entity work.kdw
    port map (sfudswkp => m, surqmwjf => elwdyh, o => pqup, zkkdtwzqz => jgjppmfn);
  
  -- Multi-driven assignments
  bfeyfswp <= "H--U";
end qhdfuqowwh;

library ieee;
use ieee.std_logic_1164.all;

entity djexayamj is
  port (qwexjnpio : buffer std_logic_vector(0 downto 2); osd : out integer);
end djexayamj;

architecture ztwek of djexayamj is
  signal a : string(2 downto 5);
  signal npsrhvm : integer;
  signal o : integer_vector(3 to 2);
  signal viwebvq : boolean_vector(0 to 0);
begin
  ap : entity work.kdw
    port map (sfudswkp => viwebvq, surqmwjf => o, o => npsrhvm, zkkdtwzqz => a);
  
  -- Single-driven assignments
  osd <= osd;
  
  -- Multi-driven assignments
  qwexjnpio <= qwexjnpio;
end ztwek;



-- Seed after: 12062849549573616415,15332573895350793837
