-- Seed: 9627345383415138297,10066901863146277547

entity kstjh is
  port (cqyxrwt : buffer integer_vector(3 to 2); iohshtvkd : linkage time);
end kstjh;

architecture yfxvstws of kstjh is
  
begin
  -- Single-driven assignments
  cqyxrwt <= (others => 0);
end yfxvstws;

entity lzfybv is
  port (mf : linkage boolean; hq : out real; krpnjwn : inout time; hz : out string(1 downto 3));
end lzfybv;

architecture xsswcvo of lzfybv is
  signal c : time;
  signal mlq : integer_vector(3 to 2);
  signal uvkoghjxdi : time;
  signal vvycd : integer_vector(3 to 2);
  signal cxenzlr : time;
  signal jgvls : integer_vector(3 to 2);
begin
  uirwztm : entity work.kstjh
    port map (cqyxrwt => jgvls, iohshtvkd => cxenzlr);
  saodogom : entity work.kstjh
    port map (cqyxrwt => vvycd, iohshtvkd => uvkoghjxdi);
  njh : entity work.kstjh
    port map (cqyxrwt => mlq, iohshtvkd => c);
end xsswcvo;

entity ligovfuv is
  port (cfkn : buffer bit_vector(2 downto 1); empw : in time; pvaiwtcpal : out real_vector(0 downto 0); xrcrnqkutz : inout real);
end ligovfuv;

architecture fvnang of ligovfuv is
  signal ofiyhlefv : time;
  signal yct : integer_vector(3 to 2);
  signal wvueao : time;
  signal oijtnvnz : integer_vector(3 to 2);
  signal ldtvqy : time;
  signal zbbgur : integer_vector(3 to 2);
  signal wmhyp : time;
  signal qiq : integer_vector(3 to 2);
begin
  qidydscjgi : entity work.kstjh
    port map (cqyxrwt => qiq, iohshtvkd => wmhyp);
  dyvqgmf : entity work.kstjh
    port map (cqyxrwt => zbbgur, iohshtvkd => ldtvqy);
  icxvjqlqim : entity work.kstjh
    port map (cqyxrwt => oijtnvnz, iohshtvkd => wvueao);
  tcsli : entity work.kstjh
    port map (cqyxrwt => yct, iohshtvkd => ofiyhlefv);
  
  -- Single-driven assignments
  pvaiwtcpal <= (others => 21.3_0);
  cfkn <= ('1', '1');
  xrcrnqkutz <= 16#E_A_D.3538A#;
end fvnang;



-- Seed after: 221589146341197943,10066901863146277547
