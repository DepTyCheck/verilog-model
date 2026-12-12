-- Seed: 2928220297846404034,17697310114287463407

entity fxin is
  port (eywjbzclzd : linkage real);
end fxin;

architecture rgsfhwm of fxin is
  
begin
  
end rgsfhwm;

entity ilhqqfyibc is
  port (fknfzz : out integer_vector(1 downto 3); pe : out integer);
end ilhqqfyibc;

architecture txiqzsfnl of ilhqqfyibc is
  signal o : real;
  signal ftr : real;
begin
  tkwuuklfic : entity work.fxin
    port map (eywjbzclzd => ftr);
  lw : entity work.fxin
    port map (eywjbzclzd => o);
  
  -- Single-driven assignments
  pe <= pe;
  fknfzz <= fknfzz;
end txiqzsfnl;

entity mjdurgm is
  port (v : buffer real);
end mjdurgm;

architecture wb of mjdurgm is
  signal lyelf : real;
  signal mgkmc : real;
  signal rmhnvyh : integer;
  signal mvqlcjimn : integer_vector(1 downto 3);
begin
  nibjvrat : entity work.ilhqqfyibc
    port map (fknfzz => mvqlcjimn, pe => rmhnvyh);
  gewplf : entity work.fxin
    port map (eywjbzclzd => mgkmc);
  z : entity work.fxin
    port map (eywjbzclzd => lyelf);
  
  -- Single-driven assignments
  v <= 2#1_1_1.0_0#;
end wb;



-- Seed after: 4452789613454635107,17697310114287463407
