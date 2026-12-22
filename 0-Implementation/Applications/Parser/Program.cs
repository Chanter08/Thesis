using System;
using System.Collections.Generic;
using System.Data;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.RegularExpressions;
using Microsoft.Data.SqlClient;
using Microsoft.VisualBasic.FileIO;

namespace Parser
{
    public class Program
    {
        static readonly string ConnString =
            Environment.GetEnvironmentVariable("THESIS_DB")
            ?? "Data Source=.\\SQLEXPRESS;Initial Catalog=historicalData;Integrated Security=True;TrustServerCertificate=True";

        static readonly string[] Countries = { "England", "Italy", "Germany", "Spain", "France" };
        static readonly string[] Bookmakers = { "B365", "BW", "GB", "IW", "LB", "PS", "SB", "SY", "WH", "VC" };

        static int Main(string[] args)
        {
            if (args.Length != 1 || !Directory.Exists(args[0]))
            {
                Console.Error.WriteLine("Usage: Parser <folder with one sub-folder per country>");
                return 1;
            }

            int failures = 0;
            foreach (var directory in Directory.GetDirectories(args[0]))
            {
                string country = Countries.FirstOrDefault(c => Path.GetFileName(directory).Contains(c));
                if (country == null) continue;

                foreach (var file in Directory.GetFiles(directory, "*.csv"))
                {
                    try
                    {
                        string season = Regex.Match(Path.GetFileName(file), @"\d{4}-\d{4}").Value;
                        if (season == "") throw new FormatException("No season (yyyy-yyyy) in file name");
                        int n = LoadFile(file, season, country);
                        Console.WriteLine($"{country} {season}: {n} matches");
                    }
                    catch (Exception e)
                    {
                        failures++;
                        Console.Error.WriteLine($"{file}: {e.Message}");
                    }
                }
            }
            return failures == 0 ? 0 : 2;
        }

        // One transaction per file, so a bad row can no longer leave half a season loaded.
        static int LoadFile(string file, string season, string country)
        {
            var rows = ReadCsv(file);
            using var conn = new SqlConnection(ConnString);
            conn.Open();
            using var tx = conn.BeginTransaction();
            foreach (var row in rows)
            {
                EnsureTeam(conn, tx, row["HomeTeam"]);
                EnsureTeam(conn, tx, row["AwayTeam"]);
                using var cmd = Procedure("hist.InsertMatch", conn, tx);
                foreach (var p in MatchParameters(row, season, country))
                    cmd.Parameters.AddWithValue(p.Key, p.Value);
                cmd.ExecuteNonQuery();
            }
            tx.Commit();
            return rows.Count;
        }

        public static Dictionary<string, object> MatchParameters(
            Dictionary<string, string> row, string season, string country)
        {
            var p = new Dictionary<string, object>
            {
                ["@date"] = row["Date"],
                ["@season"] = season,
                ["@country"] = country,
                ["@homeTeam"] = row["HomeTeam"],
                ["@awayTeam"] = row["AwayTeam"],
                ["@FTHG"] = int.Parse(row["FTHG"], CultureInfo.InvariantCulture),
                ["@FTAG"] = int.Parse(row["FTAG"], CultureInfo.InvariantCulture),
                ["@FTR"] = row["FTR"]
            };
            // Column names are generated, not typed out: the 2019 version read BWA
            // from "BWD" and SBA from "SBH".
            foreach (var bookmaker in Bookmakers)
                foreach (var outcome in new[] { "H", "D", "A" })
                    p["@" + bookmaker + outcome] = Odds(row, bookmaker + outcome);
            return p;
        }

        // Missing odds are NULL. The 2019 version could store them as 0.
        static object Odds(Dictionary<string, string> row, string column)
        {
            if (row.TryGetValue(column, out var text)
                && decimal.TryParse(text, NumberStyles.Number, CultureInfo.InvariantCulture, out var odds)
                && odds > 1)
                return odds;
            return DBNull.Value;
        }

        // Some fields are quoted ("Barry, N"), some rows carry more cells than the
        // header and some files end in blank rows.
        public static List<Dictionary<string, string>> ReadCsv(string file)
        {
            using var reader = new TextFieldParser(file, Encoding.Latin1);
            reader.SetDelimiters(",");
            var header = reader.ReadFields().Select(h => h.Trim('\uFEFF', '\u00EF', '\u00BB', '\u00BF', ' ')).ToArray();
            var rows = new List<Dictionary<string, string>>();
            while (!reader.EndOfData)
            {
                var cells = reader.ReadFields();
                var row = new Dictionary<string, string>();
                for (int i = 0; i < header.Length && i < cells.Length; i++)
                    if (header[i] != "") row[header[i]] = cells[i].Trim();
                if (row.TryGetValue("FTR", out var result) && (result == "H" || result == "D" || result == "A"))
                    rows.Add(row);
            }
            return rows;
        }

        static void EnsureTeam(SqlConnection conn, SqlTransaction tx, string team)
        {
            using (var search = Procedure("hist.SearchTeam", conn, tx))
            {
                search.Parameters.AddWithValue("@teamName", team);
                if (search.ExecuteScalar() != null) return;
            }
            using var insert = Procedure("hist.InsertTeam", conn, tx);
            insert.Parameters.AddWithValue("@teamName", team);
            insert.ExecuteNonQuery();
        }

        static SqlCommand Procedure(string name, SqlConnection conn, SqlTransaction tx) =>
            new SqlCommand(name, conn, tx) { CommandType = CommandType.StoredProcedure };
    }
}
