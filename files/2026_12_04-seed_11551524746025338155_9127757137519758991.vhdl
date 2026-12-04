-- Seed: 11551524746025338155,9127757137519758991

entity ryersa is
  port (bpnknymgf : buffer string(5 downto 5));
end ryersa;

architecture h of ryersa is
  
begin
  -- Single-driven assignments
  bpnknymgf <= bpnknymgf;
end h;

library ieee;
use ieee.std_logic_1164.all;

entity gvypqyn is
  port (qlewvbycr : linkage std_logic_vector(1 downto 3));
end gvypqyn;

architecture yfv of gvypqyn is
  signal ynde : string(5 downto 5);
  signal epge : string(5 downto 5);
begin
  seakys : entity work.ryersa
    port map (bpnknymgf => epge);
  edcysvzn : entity work.ryersa
    port map (bpnknymgf => ynde);
end yfv;



-- Seed after: 5554086007767354851,9127757137519758991
