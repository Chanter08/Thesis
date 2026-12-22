using System;
using System.Collections.Generic;
using System.Data;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Net.Http;
using Microsoft.Data.SqlClient;

namespace ELOParser
{
    public class Program
    {
        static readonly string ConnString =
            Environment.GetEnvironmentVariable("THESIS_DB")
            ?? "Data Source=.\\SQLEXPRESS;Initial Catalog=historicalData;Integrated Security=True;TrustServerCertificate=True";

        const string Api = "http://api.clubelo.com/";
        static readonly DateTime FirstDate = new DateTime(2000, 1, 1);

        // Usage: ELOParser [names.csv]
        // names.csv (team,clubelo) maps football-data names that ClubElo spells differently.
        static int Main(string[] args)
        {
            var names = args.Length > 0
                ? File.ReadAllLines(args[0]).Skip(1).Select(l => l.Split(',')).ToDictionary(c => c[0], c => c[1])
                : new Dictionary<string, string>();

            using var http = new HttpClient();
            using var conn = new SqlConnection(ConnString);
            conn.Open();

            // The 2019 version had this loop commented out and "Werder_Bremen" hard-coded.
            int missing = 0;
            foreach (var team in Teams(conn))
            {
                string club = names.TryGetValue(team, out var mapped) ? mapped : team;
                string url = Api + club.Replace(" ", "").Replace("_", "");
                try
                {
                    var ratings = ParseRatings(http.GetStringAsync(url).GetAwaiter().GetResult());
                    if (ratings.Count == 0) throw new InvalidDataException("no ratings returned");
                    using var tx = conn.BeginTransaction();
                    foreach (var r in ratings) Insert(conn, tx, team, r);
                    tx.Commit();
                    Console.WriteLine($"{team}: {ratings.Count} ratings");
                }
                catch (Exception e)
                {
                    missing++;
                    Console.Error.WriteLine($"{team} ({url}): {e.Message}");
                }
            }
            return missing == 0 ? 0 : 2;
        }

        public record Rating(DateTime From, DateTime To, decimal Elo);

        // Header: Rank,Club,Country,Level,Elo,From,To
        public static List<Rating> ParseRatings(string csv)
        {
            var lines = csv.Split('\n', StringSplitOptions.RemoveEmptyEntries);
            var header = lines[0].Trim().Split(',').ToList();
            int elo = header.IndexOf("Elo"), from = header.IndexOf("From"), to = header.IndexOf("To");
            if (elo < 0 || from < 0 || to < 0) throw new InvalidDataException("unexpected header");
            return lines.Skip(1)
                .Select(l => l.Trim().Split(','))
                .Select(c => new Rating(
                    DateTime.Parse(c[from], CultureInfo.InvariantCulture),
                    DateTime.Parse(c[to], CultureInfo.InvariantCulture),
                    decimal.Parse(c[elo], NumberStyles.Float, CultureInfo.InvariantCulture)))
                .Where(r => r.To >= FirstDate)
                .ToList();
        }

        static List<string> Teams(SqlConnection conn)
        {
            using var cmd = new SqlCommand("SELECT teamName FROM hist.Team ORDER BY teamName", conn);
            using var reader = cmd.ExecuteReader();
            var teams = new List<string>();
            while (reader.Read()) teams.Add(reader.GetString(0));
            return teams;
        }

        static void Insert(SqlConnection conn, SqlTransaction tx, string team, Rating r)
        {
            using var cmd = new SqlCommand("hist.insertELO", conn, tx) { CommandType = CommandType.StoredProcedure };
            cmd.Parameters.AddWithValue("@team", team);
            cmd.Parameters.AddWithValue("@startDate", r.From);
            cmd.Parameters.AddWithValue("@endDate", r.To);
            cmd.Parameters.AddWithValue("@rating", r.Elo);
            cmd.ExecuteNonQuery();
        }
    }
}
